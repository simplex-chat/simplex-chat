//
//  ChatAPI.swift
//  SimpleX
//
//  Created by Evgeny Poberezkin on 27/01/2022.
//  Copyright © 2022 SimpleX Chat. All rights reserved.
//
// Spec: spec/api.md | spec/architecture.md

import Foundation
import UIKit
import Dispatch
import BackgroundTasks
import SwiftUI
import StoreKit
@preconcurrency import SimpleXChat

private var chatController: chat_ctrl?

enum TerminalItem: Identifiable {
    case cmd(Date, ChatCommand)
    case res(Date, ChatAPIResult)
    case err(Date, ChatError)
    case bad(Date, String, Data?)

    var id: Date {
        switch self {
        case let .cmd(d, _): d
        case let .res(d, _): d
        case let .err(d, _): d
        case let .bad(d, _, _): d
        }
    }

    var label: String {
        switch self {
        case let .cmd(_, cmd): "> \(cmd.cmdString.prefix(30))"
        case let .res(_, res): "< \(res.responseType)"
        case let .err(_, err): "< error \(err.errorType)"
        case let .bad(_, type, _): "< * \(type)"
        }
    }

    var details: String {
        switch self {
        case let .cmd(_, cmd): cmd.cmdString
        case let .res(_, res): res.details
        case let .err(_, err): String(describing: err)
        case let .bad(_, _, json): dataToString(json)
        }
    }
}

// Spec: spec/architecture.md#beginBGTask
func beginBGTask(_ handler: (() -> Void)? = nil) -> (() -> Void) {
    var id: UIBackgroundTaskIdentifier!
    var running = true
    let endTask = {
//        logger.debug("beginBGTask: endTask \(id.rawValue)")
        if running {
            running = false
            if let h = handler {
//                logger.debug("beginBGTask: user handler")
                h()
            }
            if id != .invalid {
                UIApplication.shared.endBackgroundTask(id)
                id = .invalid
            }
        }
    }
    id = UIApplication.shared.beginBackgroundTask(expirationHandler: endTask)
//    logger.debug("beginBGTask: \(id.rawValue)")
    return endTask
}

let msgDelay: Double = 7.5
let maxTaskDuration: Double = 15

private func withBGTask<T>(bgDelay: Double? = nil, f: @escaping () -> T) -> T {
    let endTask = beginBGTask()
    DispatchQueue.global().asyncAfter(deadline: .now() + maxTaskDuration, execute: endTask)
    let r = f()
    if let d = bgDelay {
        DispatchQueue.global().asyncAfter(deadline: .now() + d, execute: endTask)
    } else {
        endTask()
    }
    return r
}

// Spec: spec/api.md#chatSendCmdSync
@inline(__always)
func chatSendCmdSync<R: ChatAPIResult>(_ cmd: ChatCommand, bgTask: Bool = true, bgDelay: Double? = nil, ctrl: chat_ctrl? = nil, log: Bool = true) throws -> R {
    let res: APIResult<R> = chatApiSendCmdSync(cmd, bgTask: bgTask, bgDelay: bgDelay, ctrl: ctrl, log: log)
    return try apiResult(res)
}

// Spec: spec/api.md#chatApiSendCmdSync
func chatApiSendCmdSync<R: ChatAPIResult>(_ cmd: ChatCommand, bgTask: Bool = true, bgDelay: Double? = nil, ctrl: chat_ctrl? = nil, retryNum: Int32 = 0, log: Bool = true) -> APIResult<R> {
    if log {
        logger.debug("chatSendCmd \(cmd.cmdType)")
    }
    let start = Date.now
    let resp: APIResult<R> = bgTask
                ? withBGTask(bgDelay: bgDelay) { sendSimpleXCmd(cmd, ctrl, retryNum: retryNum) }
                : sendSimpleXCmd(cmd, ctrl, retryNum: retryNum)
    if log {
        logger.debug("chatSendCmd \(cmd.cmdType): \(resp.responseType)")
        if case let .invalid(_, json) = resp {
            logger.debug("chatSendCmd \(cmd.cmdType) response: \(dataToString(json))")
        }
        Task {
            await TerminalItems.shared.addCommand(start, cmd.obfuscated, resp)
        }
    }
    return resp
}

// Spec: spec/api.md#chatSendCmd
@inline(__always)
func chatSendCmd<R: ChatAPIResult>(_ cmd: ChatCommand, bgTask: Bool = true, bgDelay: Double? = nil, ctrl: chat_ctrl? = nil, log: Bool = true) async throws -> R {
    let res: APIResult<R> = await chatApiSendCmd(cmd, bgTask: bgTask, bgDelay: bgDelay, ctrl: ctrl, log: log)
    return try apiResult(res)
}

// Spec: spec/api.md#chatApiSendCmdWithRetry
func chatApiSendCmdWithRetry<R: ChatAPIResult>(_ cmd: ChatCommand, bgTask: Bool = true, bgDelay: Double? = nil, inProgress: BoxedValue<Bool>? = nil, retryNum: Int32 = 0, log: Bool = true) async -> APIResult<R>? {
    let r: APIResult<R> = await chatApiSendCmd(cmd, bgTask: bgTask, bgDelay: bgDelay, retryNum: retryNum, log: log)
    if inProgress == nil || inProgress?.boxedValue == true,
       case let .error(e) = r, let alert = retryableNetworkErrorAlert(e) {
        return await withCheckedContinuation { cont in
            showRetryAlert(
                alert,
                onCancel: { _ in
                    cont.resume(returning: nil)
                },
                onRetry: {
                    let r1: APIResult<R>? = await chatApiSendCmdWithRetry(cmd, bgTask: bgTask, bgDelay: bgDelay, inProgress: inProgress, retryNum: retryNum + 1, log: log)
                    cont.resume(returning: r1)
                }
            )
        }
    } else {
        return r
    }
}

@inline(__always)
func showRetryAlert(_ alert: (title: String, message: String), onCancel: @escaping (UIAlertAction) -> Void, onRetry: @escaping () async -> Void) {
    DispatchQueue.main.async {
        showAlert(
            alert.title,
            message: alert.message,
            actions: {[
                UIAlertAction(
                    title: NSLocalizedString("Cancel", comment: "alert action"),
                    style: .cancel,
                    handler: onCancel
                ),
                UIAlertAction(
                    title: NSLocalizedString("Retry", comment: "alert action"),
                    style: .default,
                    handler: { _ in Task(operation: onRetry) }
                )
            ]}
        )
    }
}

func retryableNetworkErrorAlert(_ e: ChatError) -> (title: String, message: String)? {
    switch e {
    case let .errorAgent(.BROKER(addr, .TIMEOUT)): (
        title: NSLocalizedString("Connection timeout", comment: "alert title"),
        message: serverErrorAlertMessage(addr)
    )
    case let .errorAgent(.BROKER(addr, .NETWORK(.unknownCAError))): nil
    case let .errorAgent(.BROKER(addr, .NETWORK)): (
        title: NSLocalizedString("Connection error", comment: "alert title"),
        message: serverErrorAlertMessage(addr)
    )
    case let .errorAgent(.SMP(serverAddress, .PROXY(.BROKER(.TIMEOUT)))): (
        title: NSLocalizedString("Private routing timeout", comment: "alert title"),
        message: proxyErrorAlertMessage(serverAddress)
    )
    case let .errorAgent(.SMP(serverAddress, .PROXY(.BROKER(.NETWORK(.unknownCAError))))): nil
    case let .errorAgent(.SMP(serverAddress, .PROXY(.BROKER(.NETWORK)))): (
        title: NSLocalizedString("Private routing error", comment: "alert title"),
        message: proxyErrorAlertMessage(serverAddress)
    )
    case let .errorAgent(.PROXY(proxyServer, destServer, .protocolError(.PROXY(.BROKER(.TIMEOUT))))): (
        title: NSLocalizedString("Private routing timeout", comment: "alert title"),
        message: proxyDestinationErrorAlertMessage(proxyServer: proxyServer, destServer: destServer)
    )
    case let .errorAgent(.PROXY(proxyServer, destServer, .protocolError(.PROXY(.BROKER(.NETWORK(.unknownCAError)))))): nil
    case let .errorAgent(.PROXY(proxyServer, destServer, .protocolError(.PROXY(.BROKER(.NETWORK))))): (
        title: NSLocalizedString("Private routing error", comment: "alert title"),
        message: proxyDestinationErrorAlertMessage(proxyServer: proxyServer, destServer: destServer)
    )
    case let .errorAgent(.PROXY(proxyServer, destServer, .protocolError(.PROXY(.NO_SESSION)))): (
        title: NSLocalizedString("No private routing session", comment: "alert title"),
        message: proxyDestinationErrorAlertMessage(proxyServer: proxyServer, destServer: destServer)
    )
    case .errorAgent(.AGENT(.A_SERVICE(.timeout))): (
        title: NSLocalizedString("Connection timeout", comment: "alert title"),
        message: NSLocalizedString("The service did not respond. Please try again.", comment: "alert message")
    )
    default: nil
    }
}

func serverErrorAlertMessage(_ addr: String) -> String {
    String.localizedStringWithFormat(NSLocalizedString("Please check your network connection with %@ and try again.", comment: "alert message"), serverHostname(addr))
}

func proxyErrorAlertMessage(_ addr: String) -> String {
    String.localizedStringWithFormat(NSLocalizedString("Error connecting to forwarding server %@. Please try later.", comment: "alert message"), serverHostname(addr))
}

func proxyDestinationErrorAlertMessage(proxyServer: String, destServer: String) -> String {
    String.localizedStringWithFormat(NSLocalizedString("Forwarding server %@ failed to connect to destination server %@. Please try later.", comment: "alert message"), serverHostname(proxyServer), serverHostname(destServer))
}

// Spec: spec/api.md#chatApiSendCmd
@inline(__always)
func chatApiSendCmd<R: ChatAPIResult>(_ cmd: ChatCommand, bgTask: Bool = true, bgDelay: Double? = nil, ctrl: chat_ctrl? = nil, retryNum: Int32 = 0, log: Bool = true) async -> APIResult<R> {
    await withCheckedContinuation { cont in
        cont.resume(returning: chatApiSendCmdSync(cmd, bgTask: bgTask, bgDelay: bgDelay, ctrl: ctrl, retryNum: retryNum, log: log))
    }
}

@inline(__always)
func apiResult<R: ChatAPIResult>(_ res: APIResult<R>) throws -> R {
    switch res {
    case let .result(r): return r
    case let .error(e): throw e
    case let .invalid(type, _): throw ChatError.unexpectedResult(type: type)
    }
}

// Spec: spec/api.md#chatRecvMsg
func chatRecvMsg(_ ctrl: chat_ctrl? = nil) async -> APIResult<ChatEvent>? {
    await withCheckedContinuation { cont in
        _  = withBGTask(bgDelay: msgDelay) { () -> APIResult<ChatEvent>? in
            let evt: APIResult<ChatEvent>? = recvSimpleXMsg(ctrl)
            cont.resume(returning: evt)
            return evt
        }
    }
}

func apiGetActiveUser(ctrl: chat_ctrl? = nil) throws -> User? {
    let r: APIResult<ChatResponse0> = chatApiSendCmdSync(.showActiveUser, ctrl: ctrl)
    switch r {
    case let .result(.activeUser(user)): return user
    case .error(.error(.noActiveUser)): return nil
    default: throw r.unexpected
    }
}

func apiCreateActiveUser(_ p: Profile?, pastTimestamp: Bool = false, ctrl: chat_ctrl? = nil) throws -> User {
    let r: ChatResponse0 = try chatSendCmdSync(.createActiveUser(profile: p, pastTimestamp: pastTimestamp), ctrl: ctrl)
    if case let .activeUser(user) = r { return user }
    throw r.unexpected
}

func listUsers() throws -> [UserInfo] {
    return try listUsersResponse(chatSendCmdSync(.listUsers))
}

func listUsersAsync() async throws -> [UserInfo] {
    return try listUsersResponse(await chatSendCmd(.listUsers))
}

private func listUsersResponse(_ r: ChatResponse0) throws -> [UserInfo] {
    if case let .usersList(users) = r {
        return users.sorted { $0.user.chatViewName.compare($1.user.chatViewName) == .orderedAscending }
    }
    throw r.unexpected
}

func apiSetActiveUser(_ userId: Int64, viewPwd: String?) throws -> User {
    let r: ChatResponse0 = try chatSendCmdSync(.apiSetActiveUser(userId: userId, viewPwd: viewPwd))
    if case let .activeUser(user) = r { return user }
    throw r.unexpected
}

func apiSetActiveUserAsync(_ userId: Int64, viewPwd: String?) async throws -> User {
    let r: ChatResponse0 = try await chatSendCmd(.apiSetActiveUser(userId: userId, viewPwd: viewPwd))
    if case let .activeUser(user) = r { return user }
    throw r.unexpected
}

func apiSetAllContactReceipts(enable: Bool) async throws {
    try await sendCommandOkResp(.setAllContactReceipts(enable: enable))
}

func apiSetUserContactReceipts(_ userId: Int64, userMsgReceiptSettings: UserMsgReceiptSettings) async throws {
    try await sendCommandOkResp(.apiSetUserContactReceipts(userId: userId, userMsgReceiptSettings: userMsgReceiptSettings))
}

func apiSetUserGroupReceipts(_ userId: Int64, userMsgReceiptSettings: UserMsgReceiptSettings) async throws {
    try await sendCommandOkResp(.apiSetUserGroupReceipts(userId: userId, userMsgReceiptSettings: userMsgReceiptSettings))
}

func apiSetUserAutoAcceptMemberContacts(_ userId: Int64, enable: Bool) async throws {
    try await sendCommandOkResp(.apiSetUserAutoAcceptMemberContacts(userId: userId, enable: enable))
}

func apiSetUserAutoAcceptGroupInvitations(_ userId: Int64, enable: Bool) async throws {
    try await sendCommandOkResp(.apiSetUserAutoAcceptGroupInvitations(userId: userId, enable: enable))
}

func apiHideUser(_ userId: Int64, viewPwd: String) async throws -> User {
    try await setUserPrivacy_(.apiHideUser(userId: userId, viewPwd: viewPwd))
}

func apiUnhideUser(_ userId: Int64, viewPwd: String) async throws -> User {
    try await setUserPrivacy_(.apiUnhideUser(userId: userId, viewPwd: viewPwd))
}

func apiMuteUser(_ userId: Int64) async throws -> User {
    try await setUserPrivacy_(.apiMuteUser(userId: userId))
}

func apiUnmuteUser(_ userId: Int64) async throws -> User {
    try await setUserPrivacy_(.apiUnmuteUser(userId: userId))
}

func setUserPrivacy_(_ cmd: ChatCommand) async throws -> User {
    let r: ChatResponse1 = try await chatSendCmd(cmd)
    if case let .userPrivacy(_, updatedUser) = r { return updatedUser }
    throw r.unexpected
}

func apiDeleteUser(_ userId: Int64, _ delSMPQueues: Bool, viewPwd: String?) async throws {
    try await sendCommandOkResp(.apiDeleteUser(userId: userId, delSMPQueues: delSMPQueues, viewPwd: viewPwd))
}

func apiStartChat(ctrl: chat_ctrl? = nil) throws -> Bool {
    let r: ChatResponse0 = try chatSendCmdSync(.startChat(mainApp: true, enableSndFiles: true), ctrl: ctrl)
    switch r {
    case .chatStarted: return true
    case .chatRunning: return false
    default: throw r.unexpected
    }
}

func apiCheckChatRunning() throws -> Bool {
    let r: ChatResponse0 = try chatSendCmdSync(.checkChatRunning)
    switch r {
    case .chatRunning: return true
    case .chatStopped: return false
    default: throw r.unexpected
    }
}

func apiStopChat() async throws {
    let r: ChatResponse0 = try await chatSendCmd(.apiStopChat)
    switch r {
    case .chatStopped: return
    default: throw r.unexpected
    }
}

// Spec: spec/architecture.md#apiActivateChat
func apiActivateChat() {
    chatReopenStore()
    do {
        try sendCommandOkRespSync(.apiActivateChat(restoreChat: true))
    } catch {
        logger.error("apiActivateChat error: \(responseError(error))")
    }
}

// Spec: spec/architecture.md#apiSuspendChat
func apiSuspendChat(timeoutMicroseconds: Int) {
    do {
        try sendCommandOkRespSync(.apiSuspendChat(timeoutMicroseconds: timeoutMicroseconds))
    } catch {
        logger.error("apiSuspendChat error: \(responseError(error))")
    }
}

// Spec: spec/services/files.md#apiSetAppFilePaths
func apiSetAppFilePaths(filesFolder: String, tempFolder: String, assetsFolder: String, ctrl: chat_ctrl? = nil) throws {
    let r: ChatResponse2 = try chatSendCmdSync(.apiSetAppFilePaths(filesFolder: filesFolder, tempFolder: tempFolder, assetsFolder: assetsFolder), ctrl: ctrl)
    if case .cmdOk = r { return }
    throw r.unexpected
}

// Spec: spec/services/files.md#apiSetEncryptLocalFiles
func apiSetEncryptLocalFiles(_ enable: Bool) throws {
    try sendCommandOkRespSync(.apiSetEncryptLocalFiles(enable: enable))
}

func apiSaveAppSettings(settings: AppSettings) throws {
    try sendCommandOkRespSync(.apiSaveSettings(settings: settings))
}

func apiGetAppSettings(settings: AppSettings) throws -> AppSettings {
    let r: ChatResponse2 = try chatSendCmdSync(.apiGetSettings(settings: settings))
    if case let .appSettings(settings) = r { return settings }
    throw r.unexpected
}

func apiExportArchive(config: ArchiveConfig) async throws -> [ArchiveError] {
    let r: ChatResponse2 = try await chatSendCmd(.apiExportArchive(config: config))
    if case let .archiveExported(archiveErrors) = r { return archiveErrors }
    throw r.unexpected
}

func apiImportArchive(config: ArchiveConfig) async throws -> [ArchiveError] {
    let r: ChatResponse2 = try await chatSendCmd(.apiImportArchive(config: config))
    if case let .archiveImported(archiveErrors) = r { return archiveErrors }
    throw r.unexpected
}

func apiDeleteStorage() async throws {
    try await sendCommandOkResp(.apiDeleteStorage)
}

func apiStorageEncryption(currentKey: String = "", newKey: String = "") async throws {
    try await sendCommandOkResp(.apiStorageEncryption(config: DBEncryptionConfig(currentKey: currentKey, newKey: newKey)))
}

func testStorageEncryption(key: String, ctrl: chat_ctrl? = nil) async throws {
    try await sendCommandOkResp(.testStorageEncryption(key: key), ctrl: ctrl)
}

func apiGetChats() throws -> [ChatData] {
    let userId = try currentUserId("apiGetChats")
    return try apiChatsResponse(chatSendCmdSync(.apiGetChats(userId: userId)))
}

func apiGetChatsAsync() async throws -> [ChatData] {
    let userId = try currentUserId("apiGetChats")
    return try apiChatsResponse(await chatSendCmd(.apiGetChats(userId: userId)))
}

private func apiChatsResponse(_ r: ChatResponse0) throws -> [ChatData] {
    if case let .apiChats(_, chats) = r { return chats }
    throw r.unexpected
}

func apiGetChatTags() throws -> [ChatTag] {
    let userId = try currentUserId("apiGetChatTags")
    let r: ChatResponse0 = try chatSendCmdSync(.apiGetChatTags(userId: userId))
    if case let .chatTags(_, tags) = r { return tags }
    throw r.unexpected
}

func apiGetChatTagsAsync() async throws -> [ChatTag] {
    let userId = try currentUserId("apiGetChatTags")
    let r: ChatResponse0 = try await chatSendCmd(.apiGetChatTags(userId: userId))
    if case let .chatTags(_, tags) = r { return tags }
    throw r.unexpected
}

let loadItemsPerPage = 50

func apiGetChat(chatId: ChatId, scope: GroupChatScope?, contentTag: MsgContentTag? = nil, pagination: ChatPagination, search: String = "") async throws -> (Chat, NavigationInfo) {
    let r: ChatResponse0 = try await chatSendCmd(.apiGetChat(chatId: chatId, scope: scope, contentTag: contentTag, pagination: pagination, search: search))
    if case let .apiChat(_, chat, navInfo) = r { return (Chat.init(chat), navInfo ?? NavigationInfo()) }
    throw r.unexpected
}

func apiGetChatContentTypes(chatId: ChatId, scope: GroupChatScope? = nil) async throws -> [MsgContentTag] {
    let r: ChatResponse0 = try await chatSendCmd(.apiGetChatContentTypes(chatId: chatId, scope: scope))
    if case let .chatContentTypes(types) = r { return types.filter { if case .unknown = $0 { return false }; return true } }
    throw r.unexpected
}

func loadChat(chat: Chat, im: ItemsModel, contentTag: MsgContentTag? = nil, search: String = "", clearItems: Bool = true) async {
    await loadChat(chatId: chat.chatInfo.id, im: im, contentTag: contentTag, search: search, clearItems: clearItems)
}

func loadChat(chatId: ChatId, im: ItemsModel, contentTag: MsgContentTag? = nil, search: String = "", openAroundItemId: ChatItem.ID? = nil, clearItems: Bool = true) async {
    await MainActor.run {
        if clearItems {
            im.reversedChatItems = []
            im.chatState.clear()
        }
    }
    await apiLoadMessages(
        chatId,
        im,
        ( // pagination
            openAroundItemId != nil
            ? .around(chatItemId: openAroundItemId!, count: loadItemsPerPage)
            : (
                contentTag == nil && search == ""
                ? .initial(count: loadItemsPerPage) : .last(count: loadItemsPerPage)
            )
        ),
        contentTag,
        search,
        openAroundItemId,
        { 0...0 }
    )
}

func apiGetChatItemInfo(type: ChatType, id: Int64, scope: GroupChatScope?, itemId: Int64) async throws -> (AChatItem, ChatItemInfo) {
    let r: ChatResponse0 = try await chatSendCmd(.apiGetChatItemInfo(type: type, id: id, scope: scope, itemId: itemId))
    if case let .chatItemInfo(_, aci, chatItemInfo) = r { return (aci, chatItemInfo) }
    throw r.unexpected
}

func apiPlanForwardChatItems(type: ChatType, id: Int64, scope: GroupChatScope?, itemIds: [Int64]) async throws -> ([Int64], ForwardConfirmation?) {
    let r: ChatResponse1 = try await chatSendCmd(.apiPlanForwardChatItems(fromChatType: type, fromChatId: id, fromScope: scope, itemIds: itemIds))
    if case let .forwardPlan(_, chatItemIds, forwardConfimation) = r { return (chatItemIds, forwardConfimation) }
    throw r.unexpected
}

func apiShareChatMsgContent(shareChatType: ChatType, shareChatId: Int64, toChatType: ChatType, toChatId: Int64, toScope: GroupChatScope?, sendAsGroup: Bool) async throws -> MsgContent {
    let r: ChatResponse1 = try await chatSendCmd(.apiShareChatMsgContent(shareChatType: shareChatType, shareChatId: shareChatId, toChatType: toChatType, toChatId: toChatId, toScope: toScope, sendAsGroup: sendAsGroup))
    if case let .chatMsgContent(_, mc) = r { return mc }
    throw r.unexpected
}

func apiShareMyAddress(toChatType: ChatType, toChatId: Int64, toScope: GroupChatScope?, sendAsGroup: Bool) async throws -> MsgContent {
    let r: ChatResponse1 = try await chatSendCmd(.apiShareMyAddress(toChatType: toChatType, toChatId: toChatId, toScope: toScope, sendAsGroup: sendAsGroup))
    if case let .chatMsgContent(_, mc) = r { return mc }
    throw r.unexpected
}

func apiForwardChatItems(toChatType: ChatType, toChatId: Int64, toScope: GroupChatScope?, sendAsGroup: Bool = false, fromChatType: ChatType, fromChatId: Int64, fromScope: GroupChatScope?, itemIds: [Int64], ttl: Int?) async -> [ChatItem]? {
    let cmd: ChatCommand = .apiForwardChatItems(toChatType: toChatType, toChatId: toChatId, toScope: toScope, sendAsGroup: sendAsGroup, fromChatType: fromChatType, fromChatId: fromChatId, fromScope: fromScope, itemIds: itemIds, ttl: ttl)
    return await processSendMessageCmd(toChatType: toChatType, cmd: cmd)
}

func apiCreateChatTag(tag: ChatTagData) async throws -> [ChatTag] {
    let r: ChatResponse0 = try await chatSendCmd(.apiCreateChatTag(tag: tag))
    if case let .chatTags(_, userTags) = r {
        return userTags
    }
    throw r.unexpected
}

func apiSetChatTags(type: ChatType, id: Int64, tagIds: [Int64]) async throws -> ([ChatTag], [Int64]) {
    let r: ChatResponse0 = try await chatSendCmd(.apiSetChatTags(type: type, id: id, tagIds: tagIds))
    if case let .tagsUpdated(_, userTags, chatTags) = r {
        return (userTags, chatTags)
    }
    throw r.unexpected
}

func apiDeleteChatTag(tagId: Int64) async throws  {
    try await sendCommandOkResp(.apiDeleteChatTag(tagId: tagId))
}

func apiUpdateChatTag(tagId: Int64, tag: ChatTagData) async throws  {
    try await sendCommandOkResp(.apiUpdateChatTag(tagId: tagId, tagData: tag))
}

func apiReorderChatTags(tagIds: [Int64]) async throws {
    try await sendCommandOkResp(.apiReorderChatTags(tagIds: tagIds))
}

func apiSendMessages(type: ChatType, id: Int64, scope: GroupChatScope?, sendAsGroup: Bool = false, live: Bool = false, ttl: Int? = nil, sign: Bool = false, composedMessages: [ComposedMessage]) async -> [ChatItem]? {
    let cmd: ChatCommand = .apiSendMessages(type: type, id: id, scope: scope, sendAsGroup: sendAsGroup, live: live, ttl: ttl, sign: sign, composedMessages: composedMessages)
    return await processSendMessageCmd(toChatType: type, cmd: cmd)
}

private func processSendMessageCmd(toChatType: ChatType, cmd: ChatCommand) async -> [ChatItem]? {
    let chatModel = ChatModel.shared
    let r: APIResult<ChatResponse1>
    if toChatType == .direct {
        var cItem: ChatItem? = nil
        let endTask = beginBGTask({
            if let cItem = cItem {
                DispatchQueue.main.async {
                    chatModel.messageDelivery.removeValue(forKey: cItem.id)
                }
            }
        })
        r = await chatApiSendCmd(cmd, bgTask: false)
        if case let .result(.newChatItems(_, aChatItems)) = r {
            let cItems = aChatItems.map { $0.chatItem }
            if let cItemLast = cItems.last {
                cItem = cItemLast
                chatModel.messageDelivery[cItemLast.id] = endTask
            }
            await beginFileUploadTasks(cItems)
            return cItems
        }
        if let networkErrorAlert = networkErrorAlert(r) {
            await MainActor.run { showAlert(networkErrorAlert) }
        } else {
            sendMessageErrorAlert(r.unexpected)
        }
        endTask()
        return nil
    } else {
        r = await chatApiSendCmd(cmd, bgDelay: msgDelay)
        if case let .result(.newChatItems(_, aChatItems)) = r {
            let cItems = aChatItems.map { $0.chatItem }
            await beginFileUploadTasks(cItems)
            return cItems
        }
        sendMessageErrorAlert(r.unexpected)
        return nil
    }
}

@MainActor
func beginFileUploadTasks(_ items: [ChatItem]) {
    let m = ChatModel.shared
    for case let file? in items.map(\.file) where file.fileProtocol == .xftp {
        let fileId = file.fileId
        m.fileUploads[fileId] = beginBGTask {
            m.fileUploads.removeValue(forKey: fileId)
        }
    }
}

@MainActor
private func endFileUploadTask(_ fileId: Int64) {
    ChatModel.shared.fileUploads[fileId]?()
}

@MainActor
private func endFileUploadTasks(_ deletions: [ChatItemDeletion]) {
    for case let file? in deletions.map(\.deletedChatItem.chatItem.file) {
        endFileUploadTask(file.fileId)
    }
}

func apiCreateChatItems(noteFolderId: Int64, composedMessages: [ComposedMessage]) async -> [ChatItem]? {
    let r: APIResult<ChatResponse1> = await chatApiSendCmd(.apiCreateChatItems(noteFolderId: noteFolderId, composedMessages: composedMessages))
    if case let .result(.newChatItems(_, aChatItems)) = r { return aChatItems.map { $0.chatItem } }
    createChatItemsErrorAlert(r.unexpected)
    return nil
}

func apiReportMessage(groupId: Int64, chatItemId: Int64, reportReason: ReportReason, reportText: String) async -> [ChatItem]? {
    let r: APIResult<ChatResponse1> = await chatApiSendCmd(.apiReportMessage(groupId: groupId, chatItemId: chatItemId, reportReason: reportReason, reportText: reportText))
    if case let .result(.newChatItems(_, aChatItems)) = r { return aChatItems.map { $0.chatItem } }

    logger.error("apiReportMessage error: \(String(describing: r))")
    AlertManager.shared.showAlertMsg(
        title: "Error creating report",
        message: "Error: \(responseError(r.unexpected))"
    )
    return nil
}

private func sendMessageErrorAlert(_ r: ChatError) {
    logger.error("send message error: \(String(describing: r))")
    AlertManager.shared.showAlertMsg(
        title: "Error sending message",
        message: "Error: \(responseError(r))"
    )
}

private func createChatItemsErrorAlert(_ r: ChatError) {
    logger.error("apiCreateChatItems error: \(String(describing: r))")
    AlertManager.shared.showAlertMsg(
        title: "Error creating message",
        message: "Error: \(responseError(r))"
    )
}

func apiUpdateChatItem(type: ChatType, id: Int64, scope: GroupChatScope?, itemId: Int64, updatedMessage: UpdatedMessage, live: Bool = false) async throws -> ChatItem {
    let r: ChatResponse1 = try await chatSendCmd(.apiUpdateChatItem(type: type, id: id, scope: scope, itemId: itemId, updatedMessage: updatedMessage, live: live), bgDelay: msgDelay)
    switch r {
    case let .chatItemUpdated(_, aChatItem): return aChatItem.chatItem
    case let .chatItemNotChanged(_, aChatItem): return aChatItem.chatItem
    default: throw r.unexpected
    }
}

func apiChatItemReaction(type: ChatType, id: Int64, scope: GroupChatScope?, itemId: Int64, add: Bool, reaction: MsgReaction) async throws -> ChatItem {
    let r: ChatResponse1 = try await chatSendCmd(.apiChatItemReaction(type: type, id: id, scope: scope, itemId: itemId, add: add, reaction: reaction), bgDelay: msgDelay)
    if case let .chatItemReaction(_, _, reaction) = r { return reaction.chatReaction.chatItem }
    throw r.unexpected
}

func apiGetReactionMembers(groupId: Int64, itemId: Int64, reaction: MsgReaction) async throws -> [MemberReaction] {
    let userId = try currentUserId("apiGetReactionMemebers")
    let r: ChatResponse1 = try await chatSendCmd(.apiGetReactionMembers(userId: userId, groupId: groupId, itemId: itemId, reaction: reaction ))
    if case let .reactionMembers(_, memberReactions) = r { return memberReactions }
    throw r.unexpected
}

func apiDeleteChatItems(type: ChatType, id: Int64, scope: GroupChatScope?, itemIds: [Int64], mode: CIDeleteMode) async throws -> [ChatItemDeletion] {
    let r: ChatResponse1 = try await chatSendCmd(.apiDeleteChatItem(type: type, id: id, scope: scope, itemIds: itemIds, mode: mode), bgDelay: msgDelay)
    if case let .chatItemsDeleted(_, items, _) = r {
        await endFileUploadTasks(items)
        return items
    }
    throw r.unexpected
}

func apiDeleteMemberChatItems(groupId: Int64, itemIds: [Int64]) async throws -> [ChatItemDeletion] {
    let r: ChatResponse1 = try await chatSendCmd(.apiDeleteMemberChatItem(groupId: groupId, itemIds: itemIds), bgDelay: msgDelay)
    if case let .chatItemsDeleted(_, items, _) = r {
        await endFileUploadTasks(items)
        return items
    }
    throw r.unexpected
}

func apiArchiveReceivedReports(groupId: Int64) async throws -> ChatResponse1 {
    let r: ChatResponse1 = try await chatSendCmd(.apiArchiveReceivedReports(groupId: groupId), bgDelay: msgDelay)
    if case .groupChatItemsDeleted = r { return r }
    throw r.unexpected
}

func apiDeleteReceivedReports(groupId: Int64, itemIds: [Int64], mode: CIDeleteMode) async throws -> [ChatItemDeletion] {
    let r: ChatResponse1 = try await chatSendCmd(.apiDeleteReceivedReports(groupId: groupId, itemIds: itemIds, mode: mode), bgDelay: msgDelay)
    if case let .chatItemsDeleted(_, chatItemDeletions, _) = r { return chatItemDeletions }
    throw r.unexpected
}

func apiGetNtfToken() -> (DeviceToken?, NtfTknStatus?, NotificationsMode, String?) {
    let r: APIResult<ChatResponse2> = chatApiSendCmdSync(.apiGetNtfToken)
    switch r {
    case let .result(.ntfToken(token, status, ntfMode, ntfServer)): return (token, status, ntfMode, ntfServer)
    case .error(.errorAgent(.CMD(.PROHIBITED, _))): return (nil, nil, .off, nil)
    default:
        logger.debug("apiGetNtfToken response: \(String(describing: r))")
        return (nil, nil, .off, nil)
    }
}

func apiRegisterToken(token: DeviceToken, notificationMode: NotificationsMode) async throws -> NtfTknStatus {
    let r: ChatResponse2 = try await chatSendCmd(.apiRegisterToken(token: token, notificationMode: notificationMode))
    if case let .ntfTokenStatus(status) = r { return status }
    throw r.unexpected
}

func registerToken(token: DeviceToken) {
    let m = ChatModel.shared
    let mode = m.notificationMode
    if mode != .off && !m.tokenRegistered {
        m.tokenRegistered = true
        logger.debug("registerToken \(mode.rawValue)")
        Task {
            do {
                let status = try await apiRegisterToken(token: token, notificationMode: mode)
                await MainActor.run {
                    m.tokenStatus = status
                    if !status.workingToken {
                        m.reRegisterTknStatus = status
                    }
                }
            } catch let error {
                logger.error("registerToken apiRegisterToken error: \(responseError(error))")
            }
        }
    }
}

func tokenStatusInfo(_ status: NtfTknStatus, register: Bool) -> String {
    String.localizedStringWithFormat(NSLocalizedString("Token status: %@.", comment: "token status"), status.text)
    + "\n" + status.info(register: register)
}

func reRegisterToken(token: DeviceToken) {
    let m = ChatModel.shared
    let mode = m.notificationMode
    logger.debug("reRegisterToken \(mode.rawValue)")
    Task {
        do {
            let status = try await apiRegisterToken(token: token, notificationMode: mode)
            await MainActor.run {
                m.tokenStatus = status
                showAlert(
                    status.workingToken
                    ? NSLocalizedString("Notifications status", comment: "alert title")
                    : NSLocalizedString("Notifications error", comment: "alert title"),
                    message: tokenStatusInfo(status, register: false)
                )
            }
        } catch let error {
            logger.error("reRegisterToken apiRegisterToken error: \(responseError(error))")
            await MainActor.run {
                showAlert(
                    NSLocalizedString("Error registering for notifications", comment: "alert title"),
                    message: responseError(error)
                )
            }
        }
    }
}

func apiVerifyToken(token: DeviceToken, nonce: String, code: String) async throws {
    try await sendCommandOkResp(.apiVerifyToken(token: token, nonce: nonce, code: code))
}

func apiCheckToken(token: DeviceToken) async throws -> NtfTknStatus {
    let r: ChatResponse2 = try await chatSendCmd(.apiCheckToken(token: token))
    if case let .ntfTokenStatus(status) = r { return status }
    throw r.unexpected
}

func apiDeleteToken(token: DeviceToken) async throws {
    try await sendCommandOkResp(.apiDeleteToken(token: token))
}

func testProtoServer(server: String) async throws -> Result<(), ProtocolTestFailure> {
    let userId = try currentUserId("testProtoServer")
    let r: ChatResponse0 = try await chatSendCmd(.apiTestProtoServer(userId: userId, server: server))
    if case let .serverTestResult(_, _, testFailure) = r {
        if let t = testFailure {
            return .failure(t)
        }
        return .success(())
    }
    throw r.unexpected
}

func testChatRelay(address: String) async throws -> (RelayProfile?, RelayTestFailure?) {
    let userId = try currentUserId("testChatRelay")
    let r: ChatResponse0 = try await chatSendCmd(.apiTestChatRelay(userId: userId, address: address))
    if case let .chatRelayTestResult(_, relayProfile, relayTestFailure) = r {
        return (relayProfile, relayTestFailure)
    }
    throw r.unexpected
}

func getServerOperators() async throws -> ServerOperatorConditions {
    let r: ChatResponse0 = try await chatSendCmd(.apiGetServerOperators)
    if case let .serverOperatorConditions(conditions) = r { return conditions }
    logger.error("getServerOperators error: \(String(describing: r))")
    throw r.unexpected
}

func getServerOperatorsSync() throws -> ServerOperatorConditions {
    let r: ChatResponse0 = try chatSendCmdSync(.apiGetServerOperators)
    if case let .serverOperatorConditions(conditions) = r { return conditions }
    logger.error("getServerOperators error: \(String(describing: r))")
    throw r.unexpected
}

func setServerOperators(operators: [ServerOperator]) async throws -> ServerOperatorConditions {
    let r: ChatResponse0 = try await chatSendCmd(.apiSetServerOperators(operators: operators))
    if case let .serverOperatorConditions(conditions) = r { return conditions }
    logger.error("setServerOperators error: \(String(describing: r))")
    throw r.unexpected
}

func getUserServers() async throws -> [UserOperatorServers] {
    let userId = try currentUserId("getUserServers")
    let r: ChatResponse0 = try await chatSendCmd(.apiGetUserServers(userId: userId))
    if case let .userServers(_, userServers) = r { return userServers }
    logger.error("getUserServers error: \(String(describing: r))")
    throw r.unexpected
}

func setUserServers(userServers: [UserOperatorServers]) async throws {
    let userId = try currentUserId("setUserServers")
    let r: ChatResponse2 = try await chatSendCmd(.apiSetUserServers(userId: userId, userServers: userServers))
    if case .cmdOk = r { return }
    logger.error("setUserServers error: \(String(describing: r))")
    throw r.unexpected
}

func validateServers(userServers: [UserOperatorServers]) async throws -> ([UserServersError], [UserServersWarning]) {
    let userId = try currentUserId("validateServers")
    let r: ChatResponse0 = try await chatSendCmd(.apiValidateServers(userId: userId, userServers: userServers))
    if case let .userServersValidation(_, serverErrors, serverWarnings) = r { return (serverErrors, serverWarnings) }
    logger.error("validateServers error: \(String(describing: r))")
    throw r.unexpected
}

func getUsageConditions() async throws -> (UsageConditions, String?, UsageConditions?) {
    let r: ChatResponse0 = try await chatSendCmd(.apiGetUsageConditions)
    if case let .usageConditions(usageConditions, conditionsText, acceptedConditions) = r { return (usageConditions, conditionsText, acceptedConditions) }
    logger.error("getUsageConditions error: \(String(describing: r))")
    throw r.unexpected
}

func setConditionsNotified(conditionsId: Int64) async throws {
    let r: ChatResponse2 = try await chatSendCmd(.apiSetConditionsNotified(conditionsId: conditionsId))
    if case .cmdOk = r { return }
    logger.error("setConditionsNotified error: \(String(describing: r))")
    throw r.unexpected
}

func acceptConditions(conditionsId: Int64, operatorIds: [Int64]) async throws -> ServerOperatorConditions {
    let r: ChatResponse0 = try await chatSendCmd(.apiAcceptConditions(conditionsId: conditionsId, operatorIds: operatorIds))
    if case let .serverOperatorConditions(conditions) = r { return conditions }
    logger.error("acceptConditions error: \(String(describing: r))")
    throw r.unexpected
}

func getChatItemTTL() throws -> ChatItemTTL {
    let userId = try currentUserId("getChatItemTTL")
    return try chatItemTTLResponse(chatSendCmdSync(.apiGetChatItemTTL(userId: userId)))
}

func getChatItemTTLAsync() async throws -> ChatItemTTL {
    let userId = try currentUserId("getChatItemTTLAsync")
    return try chatItemTTLResponse(await chatSendCmd(.apiGetChatItemTTL(userId: userId)))
}

private func chatItemTTLResponse(_ r: ChatResponse0) throws -> ChatItemTTL {
    if case let .chatItemTTL(_, chatItemTTL) = r {
        if let ttl = chatItemTTL {
            return ChatItemTTL(ttl)
        } else {
            throw RuntimeError("chatItemTTLResponse: invalid ttl")
        }
    }
    throw r.unexpected
}

func setChatItemTTL(_ chatItemTTL: ChatItemTTL) async throws {
    let userId = try currentUserId("setChatItemTTL")
    try await sendCommandOkResp(.apiSetChatItemTTL(userId: userId, seconds: chatItemTTL.seconds))
}

func setChatTTL(chatType: ChatType, id: Int64, _ chatItemTTL: ChatTTL) async throws {
    let userId = try currentUserId("setChatItemTTL")
    try await sendCommandOkResp(.apiSetChatTTL(userId: userId, type: chatType, id: id, seconds: chatItemTTL.value))
}

func getNetworkConfig() async throws -> NetCfg? {
    let r: ChatResponse0 = try await chatSendCmd(.apiGetNetworkConfig)
    if case let .networkConfig(cfg) = r { return cfg }
    throw r.unexpected
}

func setNetworkConfig(_ cfg: NetCfg, ctrl: chat_ctrl? = nil) throws {
    let r: ChatResponse2 = try chatSendCmdSync(.apiSetNetworkConfig(networkConfig: cfg), ctrl: ctrl)
    if case .cmdOk = r { return }
    throw r.unexpected
}

func apiSetNetworkInfo(_ networkInfo: UserNetworkInfo) throws {
    let r: ChatResponse2 = try chatSendCmdSync(.apiSetNetworkInfo(networkInfo: networkInfo))
    if case .cmdOk = r { return }
    throw r.unexpected
}

func reconnectAllServers() async throws {
    try await sendCommandOkResp(.reconnectAllServers)
}

func reconnectServer(smpServer: String) async throws {
    let userId = try currentUserId("reconnectServer")
    try await sendCommandOkResp(.reconnectServer(userId: userId, smpServer: smpServer))
}

func apiSetChatSettings(type: ChatType, id: Int64, chatSettings: ChatSettings) async throws {
    try await sendCommandOkResp(.apiSetChatSettings(type: type, id: id, chatSettings: chatSettings))
}

func apiSetMemberSettings(_ groupId: Int64, _ groupMemberId: Int64, _ memberSettings: GroupMemberSettings) async throws {
    try await sendCommandOkResp(.apiSetMemberSettings(groupId: groupId, groupMemberId: groupMemberId, memberSettings: memberSettings))
}

func apiGetUpdatedGroupLinkData(_ groupId: Int64) async -> GroupInfo? {
    let r: APIResult<ChatResponse0> = await chatApiSendCmd(.apiGetUpdatedGroupLinkData(groupId: groupId))
    if case let .result(.groupInfo(_, groupInfo)) = r { return groupInfo }
    return nil
}

func apiContactInfo(_ contactId: Int64) async throws -> (ConnectionStats?, Profile?) {
    let r: ChatResponse0 = try await chatSendCmd(.apiContactInfo(contactId: contactId))
    if case let .contactInfo(_, _, connStats, customUserProfile) = r { return (connStats, customUserProfile) }
    throw r.unexpected
}

func apiGroupMemberInfoSync(_ groupId: Int64, _ groupMemberId: Int64) throws -> (GroupMember, ConnectionStats?) {
    let r: ChatResponse0 = try chatSendCmdSync(.apiGroupMemberInfo(groupId: groupId, groupMemberId: groupMemberId))
    if case let .groupMemberInfo(_, _, member, connStats_) = r { return (member, connStats_) }
    throw r.unexpected
}

func apiGroupMemberInfo(_ groupId: Int64, _ groupMemberId: Int64) async throws -> (GroupMember, ConnectionStats?) {
    let r: ChatResponse0 = try await chatSendCmd(.apiGroupMemberInfo(groupId: groupId, groupMemberId: groupMemberId))
    if case let .groupMemberInfo(_, _, member, connStats_) = r { return (member, connStats_) }
    throw r.unexpected
}

func apiContactQueueInfo(_ contactId: Int64) async throws -> (RcvMsgInfo?, ServerQueueInfo)? {
    let r: APIResult<ChatResponse0>? = await chatApiSendCmdWithRetry(.apiContactQueueInfo(contactId: contactId))
    if case let .result(.queueInfo(_, rcvMsgInfo, queueInfo)) = r { return (rcvMsgInfo, queueInfo) }
    if let r { throw r.unexpected } else { return nil }
}

func apiGroupMemberQueueInfo(_ groupId: Int64, _ groupMemberId: Int64) async throws -> (RcvMsgInfo?, ServerQueueInfo)? {
    let r: APIResult<ChatResponse0>? = await chatApiSendCmdWithRetry(.apiGroupMemberQueueInfo(groupId: groupId, groupMemberId: groupMemberId))
    if case let .result(.queueInfo(_, rcvMsgInfo, queueInfo)) = r { return (rcvMsgInfo, queueInfo) }
    if let r { throw r.unexpected } else { return nil }
}

func apiSwitchContact(contactId: Int64) throws -> ConnectionStats {
    let r: ChatResponse0 = try chatSendCmdSync(.apiSwitchContact(contactId: contactId))
    if case let .contactSwitchStarted(_, _, connectionStats) = r { return connectionStats }
    throw r.unexpected
}

func apiSwitchGroupMember(_ groupId: Int64, _ groupMemberId: Int64) throws -> ConnectionStats {
    let r: ChatResponse0 = try chatSendCmdSync(.apiSwitchGroupMember(groupId: groupId, groupMemberId: groupMemberId))
    if case let .groupMemberSwitchStarted(_, _, _, connectionStats) = r { return connectionStats }
    throw r.unexpected
}

func apiAbortSwitchContact(_ contactId: Int64) throws -> ConnectionStats {
    let r: ChatResponse0 = try chatSendCmdSync(.apiAbortSwitchContact(contactId: contactId))
    if case let .contactSwitchAborted(_, _, connectionStats) = r { return connectionStats }
    throw r.unexpected
}

func apiAbortSwitchGroupMember(_ groupId: Int64, _ groupMemberId: Int64) throws -> ConnectionStats {
    let r: ChatResponse0 = try chatSendCmdSync(.apiAbortSwitchGroupMember(groupId: groupId, groupMemberId: groupMemberId))
    if case let .groupMemberSwitchAborted(_, _, _, connectionStats) = r { return connectionStats }
    throw r.unexpected
}

func apiSyncContactRatchet(_ contactId: Int64, _ force: Bool) throws -> ConnectionStats {
    let r: ChatResponse0 = try chatSendCmdSync(.apiSyncContactRatchet(contactId: contactId, force: force))
    if case let .contactRatchetSyncStarted(_, _, connectionStats) = r { return connectionStats }
    throw r.unexpected
}

func apiSyncGroupMemberRatchet(_ groupId: Int64, _ groupMemberId: Int64, _ force: Bool) throws -> (GroupMember, ConnectionStats) {
    let r: ChatResponse0 = try chatSendCmdSync(.apiSyncGroupMemberRatchet(groupId: groupId, groupMemberId: groupMemberId, force: force))
    if case let .groupMemberRatchetSyncStarted(_, _, member, connectionStats) = r { return (member, connectionStats) }
    throw r.unexpected
}

func apiGetContactCode(_ contactId: Int64) async throws -> (Contact, String) {
    let r: ChatResponse0 = try await chatSendCmd(.apiGetContactCode(contactId: contactId))
    if case let .contactCode(_, contact, connectionCode) = r { return (contact, connectionCode) }
    throw r.unexpected
}

func apiGetGroupMemberCode(_ groupId: Int64, _ groupMemberId: Int64) async throws -> (GroupMember, String) {
    let r: ChatResponse0 = try await chatSendCmd(.apiGetGroupMemberCode(groupId: groupId, groupMemberId: groupMemberId))
    if case let .groupMemberCode(_, _, member, connectionCode) = r { return (member, connectionCode) }
    throw r.unexpected
}

func apiVerifyContact(_ contactId: Int64, connectionCode: String?) -> (Bool, String)? {
    let r: APIResult<ChatResponse0> = chatApiSendCmdSync(.apiVerifyContact(contactId: contactId, connectionCode: connectionCode))
    if case let .result(.connectionVerified(_, verified, expectedCode)) = r { return (verified, expectedCode) }
    logger.error("apiVerifyContact error: \(String(describing: r))")
    return nil
}

func apiVerifyGroupMember(_ groupId: Int64, _ groupMemberId: Int64, connectionCode: String?) -> (Bool, String)? {
    let r: APIResult<ChatResponse0> = chatApiSendCmdSync(.apiVerifyGroupMember(groupId: groupId, groupMemberId: groupMemberId, connectionCode: connectionCode))
    if case let .result(.connectionVerified(_, verified, expectedCode)) = r { return (verified, expectedCode) }
    logger.error("apiVerifyGroupMember error: \(String(describing: r))")
    return nil
}

func apiAddContact(incognito: Bool) async -> (CreatedConnLink, PendingContactConnection)? {
    guard let userId = ChatModel.shared.currentUser?.userId else {
        logger.error("apiAddContact: no current user")
        return nil
    }
    let r: APIResult<ChatResponse1>? = await chatApiSendCmdWithRetry(.apiAddContact(userId: userId, incognito: incognito), bgTask: false)
    if case let .result(.invitation(_, connLinkInv, connection)) = r { return (connLinkInv, connection) }
    if let r { await MainActor.run { showAlert(connectionErrorAlert(r)) } }
    return nil
}

func apiSetConnectionIncognito(connId: Int64, incognito: Bool) async throws -> PendingContactConnection? {
    let r: ChatResponse1 = try await chatSendCmd(.apiSetConnectionIncognito(connId: connId, incognito: incognito))
    if case let .connectionIncognitoUpdated(_, toConnection) = r { return toConnection }
    throw r.unexpected
}

func apiChangeConnectionUser(connId: Int64, userId: Int64) async throws -> PendingContactConnection? {
    let r: APIResult<ChatResponse1>? = await chatApiSendCmdWithRetry(.apiChangeConnectionUser(connId: connId, userId: userId))
    if case let .result(.connectionUserChanged(_, _, toConnection, _)) = r {return toConnection}
    if let r { throw r.unexpected } else { return nil }
}

func apiConnectPlan(connLink: String, resolveMode: PlanResolveMode = .unknown, linkOwnerSig: LinkOwnerSig? = nil, inProgress: BoxedValue<Bool>) async -> ConnectionPlanResult? {
    guard let userId = ChatModel.shared.currentUser?.userId else {
        logger.error("apiConnectPlan: no current user")
        return nil
    }
    let r: APIResult<ChatResponse1>? = await chatApiSendCmdWithRetry(.apiConnectPlan(userId: userId, connLink: connLink, resolveMode: resolveMode, linkOwnerSig: linkOwnerSig), inProgress: inProgress)
    if case let .result(.connectionPlan(_, connLink, planSimplexName, otherSimplexName, connPlan)) = r {
        return ConnectionPlanResult(connLink: connLink, planSimplexName: planSimplexName, otherSimplexName: otherSimplexName, connectionPlan: connPlan)
    }
    // a .never (typing) search that matches nothing locally is not an error to surface
    if case .error(.error(.notResolvedLocally)) = r { return nil }
    if let r { await apiConnectResponseAlert(r) }
    return nil
}

func apiConnect(incognito: Bool, connLink: CreatedConnLink) async -> (ConnReqType, PendingContactConnection)? {
    guard let userId = ChatModel.shared.currentUser?.userId else {
        logger.error("apiConnect: no current user")
        return nil
    }
    let r: APIResult<ChatResponse1>? = await chatApiSendCmdWithRetry(.apiConnect(userId: userId, incognito: incognito, connLink: connLink))
    let m = ChatModel.shared
    switch r {
    case let .result(.sentConfirmation(_, connection)):
        return (.invitation, connection)
    case let .result(.sentInvitation(_, connection)):
        return (.contact, connection)
    case let .result(.contactAlreadyExists(_, contact)):
        if let c = m.getContactChat(contact.contactId) {
            ItemsModel.shared.loadOpenChat(c.id)
        }
        await contactAlreadyExistsAlert(contact)
        return nil
    default: ()
    }
    if let r { await apiConnectResponseAlert(r, noticeTarget: LinkNoticeTarget(connLink)) }
    return nil
}

private func apiConnectResponseAlert<R>(_ r: APIResult<R>, noticeTarget: LinkNoticeTarget = .contact) async {
    await MainActor.run {
        switch r.unexpected {
        case let .error(.linkNotice(expiresAt)):
            showLinkNoticeAlert(noticeTarget, expiresAt: expiresAt)
        case .error(.invalidConnReq):
            showAlert(
                NSLocalizedString("Invalid connection link", comment: ""),
                message: NSLocalizedString("Please check that you used the correct link or ask your contact to send you another one.", comment: "")
            )
        case .error(.unsupportedConnReq):
            showAlert(
                NSLocalizedString("Unsupported connection link", comment: ""),
                message: NSLocalizedString("This link requires a newer app version. Please upgrade the app or ask your contact to send a compatible link.", comment: "")
            )
        case let .error(.simplexDomainNotReady(domain, err)):
            switch err {
            case .noValidLink:
                showAlert(
                    NSLocalizedString("No valid link", comment: ""),
                    message: String.localizedStringWithFormat(NSLocalizedString("The SimpleX name %@ is registered, but it has no valid link.", comment: ""), domain.fullDomainName)
                )
            case .unknownDomain:
                showAlert(
                    NSLocalizedString("Unconfirmed name", comment: ""),
                    message: String.localizedStringWithFormat(NSLocalizedString("The SimpleX name %@ is registered, but not added to profile. Please add it to your address or channel profile, if you are the owner.", comment: ""), domain.fullDomainName)
                )
            case let .nameWarning(warning):
                showNameWarningAlert(domain: domain, warning: warning, own: false, openExistingChat: nil, cleanup: nil)
            }
        case .errorAgent(.NO_NAME_SERVERS):
            showAlert(
                NSLocalizedString("SimpleX name error", comment: ""),
                message: NSLocalizedString("None of your servers are set to resolve SimpleX names. Configure servers, or use a connection link.", comment: "")
            )
        case .errorAgent(.SMP(_, .AUTH)):
            showAlert(
                NSLocalizedString("Connection link removed", comment: ""),
                message: NSLocalizedString("Your contact removed this link, or it was a one-time link that was already used.\nTo connect, ask your contact to create a new link.", comment: "")
            )
        case .errorAgent(.CONN(.DUPLICATE, _)):
            showAlert(
                NSLocalizedString("Already connected?", comment: ""),
                message: String.localizedStringWithFormat(NSLocalizedString("It seems like you are already connected via this link. If it is not the case, there was an error (%@).", comment: ""), "CONN DUPLICATE")
            )
        case let .errorAgent(.SMP(_, .BLOCKED(info))):
            showAlert(
                NSLocalizedString("Connection blocked", comment: ""),
                message: String.localizedStringWithFormat(NSLocalizedString("Connection is blocked by server operator:\n%@", comment: ""), info.reason.text),
                actions: {[
                    okAlertAction,
                    UIAlertAction(title: NSLocalizedString("How it works", comment: ""), style: .default) { _ in
                        DispatchQueue.main.async {
                            UIApplication.shared.open(contentModerationPostLink)
                        }
                    }
                ]}
            )
        case .errorAgent(.SMP(_, .QUOTA)):
            showAlert(
                NSLocalizedString("Undelivered messages", comment: ""),
                message: NSLocalizedString("The connection reached the limit of undelivered messages, your contact may be offline.", comment: "")
            )
        case let .errorAgent(.INTERNAL(internalErr)):
            if internalErr == "SEUniqueID" {
                showAlert(
                    NSLocalizedString("Already connected?", comment: ""),
                    message: String.localizedStringWithFormat(NSLocalizedString("It seems like you are already connected via this link. If it is not the case, there was an error (%@).", comment: ""), internalErr)
                )
            } else {
                showAlert(connectionErrorAlert(r))
            }
        case let .errorAgent(.SMP(serverAddress, .NAME(nameErr))):
            switch nameErr {
            case .NOT_FOUND:
                showAlert(
                    NSLocalizedString("Name not registered", comment: "alert title"),
                    message: NSLocalizedString("This SimpleX name is not registered. See if it is available at simplex.domains.", comment: "alert message"),
                    actions: {[
                        UIAlertAction(title: NSLocalizedString("Open simplex.domains", comment: "alert action"), style: .default) { _ in
                            openBrowserAlert(uri: "https://simplex.domains")
                        },
                        okAlertAction
                    ]}
                )
            case .NO_RESOLVER:
                showAlert(
                    NSLocalizedString("SimpleX name error", comment: ""),
                    message: String.localizedStringWithFormat(NSLocalizedString("Server %@ does not support name resolution. Configure servers, or use a connection link.", comment: ""), serverAddress)
                )
            case let .RESOLVER(resolverErr):
                showAlert(
                    NSLocalizedString("SimpleX name error", comment: ""),
                    message: String.localizedStringWithFormat(NSLocalizedString("Resolver error: %@", comment: ""), resolverErr)
                )
            }
        default: showAlert(connectionErrorAlert(r))
        }
    }
}

func connErrorText(_ e: ChatError) -> String {
    switch e {
    case .error(.invalidConnReq):
        NSLocalizedString("Invalid connection link", comment: "conn error description")
    case .error(.unsupportedConnReq):
        NSLocalizedString("Unsupported connection link", comment: "conn error description")
    case .errorAgent(.SMP(_, .AUTH)):
        NSLocalizedString("Connection link removed", comment: "conn error description")
    case let .errorAgent(.SMP(_, .BLOCKED(info))):
        String.localizedStringWithFormat(NSLocalizedString("Connection blocked: %@", comment: "conn error description"), info.reason.text)
    case .errorAgent(.SMP(_, .QUOTA)):
        NSLocalizedString("The connection reached the limit of undelivered messages", comment: "conn error description")
    default:
        if getNetworkErrorAlert(e) != nil {
            NSLocalizedString("Network error", comment: "conn error description")
        } else {
            String.localizedStringWithFormat(NSLocalizedString("Error: %@", comment: "conn error description"), responseError(e))
        }
    }
}

func contactAlreadyExistsAlert(_ contact: Contact) async {
    await MainActor.run {
        showAlert(
            NSLocalizedString("Contact already exists", comment: ""),
            message: String.localizedStringWithFormat(NSLocalizedString("You are already connected to %@.", comment: ""), contact.displayName)
        )
    }
}

private func connectionErrorAlert<R>(_ r: APIResult<R>) -> (title: String, message: String?) {
    networkErrorAlert(r) ?? (
        title: NSLocalizedString("Connection error", comment: ""),
        message: String.localizedStringWithFormat(NSLocalizedString("Error: %@", comment: ""), responseError(r.unexpected))
    )
}

func apiPrepareContact(connLink: CreatedConnLink, contactShortLinkData: ContactShortLinkData, verifiedDomain: SimplexDomain? = nil) async throws -> ChatData {
    let userId = try currentUserId("apiPrepareContact")
    let r: ChatResponse1 = try await chatSendCmd(.apiPrepareContact(userId: userId, connLink: connLink, contactShortLinkData: contactShortLinkData, verifiedDomain: verifiedDomain))
    if case let .newPreparedChat(_, chat) = r { return chat }
    throw r.unexpected
}

func apiPrepareGroup(connLink: CreatedConnLink, directLink: Bool, groupShortLinkData: GroupShortLinkData, verifiedDomain: SimplexDomain? = nil) async throws -> ChatData {
    let userId = try currentUserId("apiPrepareGroup")
    let r: ChatResponse1 = try await chatSendCmd(.apiPrepareGroup(userId: userId, connLink: connLink, directLink: directLink, groupShortLinkData: groupShortLinkData, verifiedDomain: verifiedDomain))
    if case let .newPreparedChat(_, chat) = r { return chat }
    throw r.unexpected
}

func apiChangePreparedContactUser(contactId: Int64, newUserId: Int64) async throws -> Contact {
    let r: ChatResponse1 = try await chatSendCmd(.apiChangePreparedContactUser(contactId: contactId, newUserId: newUserId))
    if case let .contactUserChanged(_, _, _, toContact) = r {return toContact}
    throw r.unexpected
}

func apiChangePreparedGroupUser(groupId: Int64, newUserId: Int64) async throws -> GroupInfo {
    let r: ChatResponse1 = try await chatSendCmd(.apiChangePreparedGroupUser(groupId: groupId, newUserId: newUserId))
    if case let .groupUserChanged(_, _, _, toGroup) = r {return toGroup}
    throw r.unexpected
}

func apiConnectPreparedContact(contactId: Int64, incognito: Bool, msg: MsgContent?) async -> Contact? {
    let r: APIResult<ChatResponse1>? = await chatApiSendCmdWithRetry(.apiConnectPreparedContact(contactId: contactId, incognito: incognito, msg: msg))
    if case let .result(.startedConnectionToContact(_, contact)) = r { return contact }
    if let r { await apiConnectResponseAlert(r) }
    return nil
}

func apiConnectPreparedGroup(groupId: Int64, noticeTarget: LinkNoticeTarget, incognito: Bool, msg: MsgContent?) async -> (GroupInfo, [RelayConnectionResult])? {
    let r: APIResult<ChatResponse1>? = await chatApiSendCmdWithRetry(.apiConnectPreparedGroup(groupId: groupId, incognito: incognito, msg: msg))
    if case let .result(.startedConnectionToGroup(_, groupInfo, relayResults)) = r { return (groupInfo, relayResults) }
    if let r { await apiConnectResponseAlert(r, noticeTarget: noticeTarget) }
    return nil
}

func apiConnectContactViaAddress(incognito: Bool, contactId: Int64) async -> Contact? {
    guard let userId = ChatModel.shared.currentUser?.userId else {
        logger.error("apiConnectContactViaAddress: no current user")
        return nil
    }
    let r: APIResult<ChatResponse1>? = await chatApiSendCmdWithRetry(.apiConnectContactViaAddress(userId: userId, incognito: incognito, contactId: contactId))
    if case let .result(.sentInvitationToContact(_, contact, _)) = r { return contact }
    if let r {
        logger.error("apiConnectContactViaAddress error: \(responseError(r.unexpected))")
        await MainActor.run {
            if case let .error(.linkNotice(expiresAt)) = r.unexpected {
                showLinkNoticeAlert(.contact, expiresAt: expiresAt)
            } else {
                showAlert(connectionErrorAlert(r))
            }
        }
    }
    return nil
}

@discardableResult
func apiDeleteChat(type: ChatType, id: Int64, chatDeleteMode: ChatDeleteMode = .full(notify: true), notice: LinkNotice? = nil) async throws -> GroupInfo? {
    let chatId = type.rawValue + id.description
    DispatchQueue.main.async { ChatModel.shared.deletedChats.insert(chatId) }
    defer { DispatchQueue.main.async { ChatModel.shared.deletedChats.remove(chatId) } }
    let r: ChatResponse1 = try await chatSendCmd(.apiDeleteChat(type: type, id: id, chatDeleteMode: chatDeleteMode, notice: notice), bgTask: false)
    if case .direct = type, case .contactDeleted = r { return nil }
    if case .contactConnection = type, case .contactConnectionDeleted = r { return nil }
    if case .group = type, case let .groupDeletedUser(_, groupInfo) = r { return groupInfo }
    throw r.unexpected
}

func apiDeleteContact(id: Int64, chatDeleteMode: ChatDeleteMode = .full(notify: true), notice: LinkNotice? = nil) async throws -> Contact {
    let type: ChatType = .direct
    let chatId = type.rawValue + id.description
    if case .full = chatDeleteMode {
        DispatchQueue.main.async { ChatModel.shared.deletedChats.insert(chatId) }
    }
    defer {
        if case .full = chatDeleteMode {
            DispatchQueue.main.async { ChatModel.shared.deletedChats.remove(chatId) }
        }
    }
    let r: ChatResponse1 = try await chatSendCmd(.apiDeleteChat(type: type, id: id, chatDeleteMode: chatDeleteMode, notice: notice), bgTask: false)
    if case let .contactDeleted(_, contact) = r { return contact }
    throw r.unexpected
}

@discardableResult
func deleteChat(_ chat: Chat, chatDeleteMode: ChatDeleteMode = .full(notify: true), notice: LinkNotice? = nil) async -> Bool {
    do {
        let cInfo = chat.chatInfo
        let groupInfo = try await apiDeleteChat(type: cInfo.chatType, id: cInfo.apiId, chatDeleteMode: chatDeleteMode, notice: notice)
        await MainActor.run {
            if chatDeleteMode.isEntity, let groupInfo {
                ChatModel.shared.updateGroup(groupInfo)
            } else {
                ChatModel.shared.removeChat(cInfo.id)
            }
        }
        return true
    } catch let error {
        logger.error("deleteChat apiDeleteChat error: \(responseError(error))")
        AlertManager.shared.showAlertMsg(
            title: "Error deleting chat!",
            message: "Error: \(responseError(error))"
        )
        return false
    }
}

func deleteContactChat(_ chat: Chat, chatDeleteMode: ChatDeleteMode = .full(notify: true), notice: LinkNotice? = nil) async -> Alert? {
    do {
        let cInfo = chat.chatInfo
        let ct = try await apiDeleteContact(id: cInfo.apiId, chatDeleteMode: chatDeleteMode, notice: notice)
        await MainActor.run {
            switch chatDeleteMode {
            case .full:
                ChatModel.shared.removeChat(cInfo.id)
            case .entity, .archive:
                ChatModel.shared.updateContact(ct)
                ChatTagsModel.shared.addPresetChatTags(.direct(contact: ct), chat.chatStats)
                ChatTagsModel.shared.removePresetChatTags(cInfo, chat.chatStats)
            }
        }
    } catch let error {
        logger.error("deleteContactChat apiDeleteContact error: \(responseError(error))")
        let title: LocalizedStringKey = if case .archive = chatDeleteMode { "Error archiving contact" } else { "Error deleting chat!" }
        return mkAlert(
            title: title,
            message: "Error: \(responseError(error))"
        )
    }
    return nil
}


func apiClearChat(type: ChatType, id: Int64) async throws -> ChatInfo {
    let r: ChatResponse1 = try await chatSendCmd(.apiClearChat(type: type, id: id), bgTask: false)
    if case let .chatCleared(_, updatedChatInfo) = r { return updatedChatInfo }
    throw r.unexpected
}

func clearChat(_ chat: Chat) async {
    do {
        let cInfo = chat.chatInfo
        let updatedChatInfo = try await apiClearChat(type: cInfo.chatType, id: cInfo.apiId)
        DispatchQueue.main.async { ChatModel.shared.clearChat(updatedChatInfo) }
    } catch {
        logger.error("clearChat apiClearChat error: \(responseError(error))")
    }
}

func apiListContacts() throws -> [Contact] {
    let userId = try currentUserId("apiListContacts")
    let r: ChatResponse1 = try chatSendCmdSync(.apiListContacts(userId: userId))
    if case let .contactsList(_, contacts) = r { return contacts }
    throw r.unexpected
}

func apiUpdateProfile(profile: Profile) async throws -> (Profile, [Contact])? {
    let userId = try currentUserId("apiUpdateProfile")
    let r: APIResult<ChatResponse1> = await chatApiSendCmd(.apiUpdateProfile(userId: userId, profile: profile))
    switch r {
    case .result(.userProfileNoChange): return (profile, [])
    case let .result(.userProfileUpdated(_, _, toProfile, updateSummary)): return (toProfile, updateSummary.changedContacts)
    case .error(.errorStore(.duplicateName)), .error(.error(.userExists)): return nil;
    default:
        await MainActor.run {
            showErrorAlert(r.unexpected, NSLocalizedString("Error saving profile", comment: "alert title"))
        }
        throw r.unexpected
    }
}

func apiSetProfileAddress(on: Bool) async throws -> User? {
    let userId = try currentUserId("apiSetProfileAddress")
    let r: ChatResponse1 = try await chatSendCmd(.apiSetProfileAddress(userId: userId, on: on))
    switch r {
    case .userProfileNoChange: return nil
    case let .userProfileUpdated(user, _, _, _): return user
    default: throw r.unexpected
    }
}

func showSetSimplexNameError<R>(_ r: APIResult<R>, isChannel: Bool) async {
    if case let .error(.simplexDomainNotReady(domain, .noValidLink)) = r.unexpected {
        let format = isChannel
            ? NSLocalizedString("The SimpleX name #%@ is registered without channel link. Add channel link to the name via the registration page.", comment: "alert message")
            : NSLocalizedString("The SimpleX name @%@ is registered without SimpleX address. Add your SimpleX address to the name via the registration page.", comment: "alert message")
        await MainActor.run {
            showAlert(NSLocalizedString("Error saving name", comment: "alert title"), message: String.localizedStringWithFormat(format, domain.fullDomainName))
        }
    } else {
        await apiConnectResponseAlert(r)
    }
}

func apiSetUserDomain(_ simplexDomain: String?) async throws -> User {
    let userId = try currentUserId("apiSetUserDomain")
    let r: APIResult<ChatResponse1> = await chatApiSendCmd(.apiSetUserDomain(userId: userId, simplexDomain: simplexDomain))
    switch r {
    case let .result(.userProfileUpdated(user, _, _, _)): return user
    case let .result(.userProfileNoChange(user)): return user
    default:
        await showSetSimplexNameError(r, isChannel: false)
        throw r.unexpected
    }
}

func apiVerifyContactDomain(_ contactId: Int64) async throws -> (Contact, String?) {
    let r: ChatResponse2 = try await chatSendCmd(.apiVerifyContactDomain(contactId: contactId))
    if case let .contactDomainVerified(_, contact, verificationFailure) = r { return (contact, verificationFailure) }
    throw r.unexpected
}

func apiVerifyGroupDomain(_ groupId: Int64) async throws -> (GroupInfo, String?) {
    let r: ChatResponse2 = try await chatSendCmd(.apiVerifyGroupDomain(groupId: groupId))
    if case let .groupDomainVerified(_, groupInfo, verificationFailure) = r { return (groupInfo, verificationFailure) }
    throw r.unexpected
}

func apiSetContactPrefs(contactId: Int64, preferences: Preferences) async throws -> Contact? {
    let r: ChatResponse1 = try await chatSendCmd(.apiSetContactPrefs(contactId: contactId, preferences: preferences))
    if case let .contactPrefsUpdated(_, _, toContact) = r { return toContact }
    throw r.unexpected
}

func apiSetContactAlias(contactId: Int64, localAlias: String) async throws -> Contact? {
    let r: ChatResponse1 = try await chatSendCmd(.apiSetContactAlias(contactId: contactId, localAlias: localAlias))
    if case let .contactAliasUpdated(_, toContact) = r { return toContact }
    throw r.unexpected
}

func apiSetGroupAlias(groupId: Int64, localAlias: String) async throws -> GroupInfo? {
    let r: ChatResponse1 = try await chatSendCmd(.apiSetGroupAlias(groupId: groupId, localAlias: localAlias))
    if case let .groupAliasUpdated(_, toGroup) = r { return toGroup }
    throw r.unexpected
}

func apiSetConnectionAlias(connId: Int64, localAlias: String) async throws -> PendingContactConnection? {
    let r: ChatResponse1 = try await chatSendCmd(.apiSetConnectionAlias(connId: connId, localAlias: localAlias))
    if case let .connectionAliasUpdated(_, toConnection) = r { return toConnection }
    throw r.unexpected
}

func apiSetUserUIThemes(userId: Int64, themes: ThemeModeOverrides?) async -> Bool {
    do {
        try await sendCommandOkResp(.apiSetUserUIThemes(userId: userId, themes: themes))
        return true
    } catch {
        logger.error("apiSetUserUIThemes bad response: \(responseError(error))")
        return false
    }
}

func apiSetChatUIThemes(chatId: ChatId, themes: ThemeModeOverrides?) async -> Bool {
    do {
        try await sendCommandOkResp(.apiSetChatUIThemes(chatId: chatId, themes: themes))
        return true
    } catch {
        logger.error("apiSetChatUIThemes bad response: \(responseError(error))")
        return false
    }
}


func apiCreateUserAddress() async throws -> CreatedConnLink? {
    let userId = try currentUserId("apiCreateUserAddress")
    let r: APIResult<ChatResponse1>? = await chatApiSendCmdWithRetry(.apiCreateMyAddress(userId: userId))
    if case let .result(.userContactLinkCreated(_, connLink)) = r { return connLink }
    if case let .error(.errorAgent(.NOTICE(server, preset, expires))) = r {
        showClientNotice(server, preset, expires)
        return nil
    }
    if let r { throw r.unexpected } else { return nil }
}

func apiDeleteUserAddress() async throws -> User? {
    let userId = try currentUserId("apiDeleteUserAddress")
    let r: APIResult<ChatResponse1>? = await chatApiSendCmdWithRetry(.apiDeleteMyAddress(userId: userId))
    if case let .result(.userContactLinkDeleted(user)) = r { return user }
    if let r { throw r.unexpected } else { return nil }
}

func apiGetUserAddress() throws -> UserContactLink? {
    let userId = try currentUserId("apiGetUserAddress")
    return try userAddressResponse(chatApiSendCmdSync(.apiShowMyAddress(userId: userId)))
}

func apiGetUserAddressAsync() async throws -> UserContactLink? {
    let userId = try currentUserId("apiGetUserAddressAsync")
    return try userAddressResponse(await chatApiSendCmd(.apiShowMyAddress(userId: userId)))
}

private func userAddressResponse(_ r: APIResult<ChatResponse1>) throws -> UserContactLink? {
    switch r {
    case let .result(.userContactLink(_, contactLink)): return contactLink
    case .error(.errorStore(storeError: .userContactLinkNotFound)): return nil
    default: throw r.unexpected
    }
}

func apiAddMyAddressShortLink() async throws -> UserContactLink? {
    let userId = try currentUserId("apiAddMyAddressShortLink")
    let r: APIResult<ChatResponse1>? = await chatApiSendCmdWithRetry(.apiAddMyAddressShortLink(userId: userId))
    if case let .result(.userContactLink(_, contactLink)) = r { return contactLink }
    if let r { throw r.unexpected } else { return nil }
}

func apiSetUserAddressSettings(_ settings: AddressSettings) async throws -> UserContactLink? {
    let userId = try currentUserId("apiSetUserAddressSettings")
    let r: APIResult<ChatResponse1>? = await chatApiSendCmdWithRetry(.apiSetAddressSettings(userId: userId, addressSettings: settings))
    switch r {
    case let .result(.userContactLinkUpdated(_, contactLink)): return contactLink
    case .error(.errorStore(storeError: .userContactLinkNotFound)): return nil
    default: if let r { throw r.unexpected } else { return nil }
    }
}

func apiAcceptContactRequest(incognito: Bool, contactReqId: Int64) async -> Contact? {
    let r: APIResult<ChatResponse1>? = await chatApiSendCmdWithRetry(.apiAcceptContact(incognito: incognito, contactReqId: contactReqId))

    if case let .result(.acceptingContactRequest(_, contact)) = r { return contact }
    if case .error(.errorAgent(.SMP(_, .AUTH))) = r {
        await MainActor.run { showAlert(
            NSLocalizedString("Connection link removed", comment: ""),
            message: NSLocalizedString("The sender deleted the connection request.", comment: "")
        ) }
    } else if let r {
        if let networkErrorAlert = networkErrorAlert(r) {
            await MainActor.run { showAlert(networkErrorAlert) }
        } else {
            logger.error("apiAcceptContactRequest error: \(String(describing: r))")
            await MainActor.run { showAlert(
                NSLocalizedString("Error accepting contact request", comment: ""),
                message: String.localizedStringWithFormat(NSLocalizedString("Error: %@", comment: ""), responseError(r.unexpected))
            ) }
        }
    }
    return nil
}

func apiRejectContactRequest(contactReqId: Int64) async throws -> Contact? {
    let r: ChatResponse1 = try await chatSendCmd(.apiRejectContact(contactReqId: contactReqId))
    if case let .contactRequestRejected(_, _, contact_) = r { return contact_ }
    throw r.unexpected
}

func apiChatRead(type: ChatType, id: Int64) async throws {
    try await sendCommandOkResp(.apiChatRead(type: type, id: id, scope: nil))
}

func apiSupportChatRead(type: ChatType, id: Int64, scope: GroupChatScope) async throws -> (GroupInfo, GroupMember) {
    let r: ChatResponse2 = try await chatSendCmd(.apiChatRead(type: type, id: id, scope: scope))
    if case let .memberSupportChatRead(_, groupInfo, member) = r { return (groupInfo, member) }
    throw r.unexpected
}

func apiChatItemsRead(type: ChatType, id: Int64, scope: GroupChatScope?, itemIds: [Int64]) async throws -> ChatInfo {
    let r: ChatResponse1 = try await chatSendCmd(.apiChatItemsRead(type: type, id: id, scope: scope, itemIds: itemIds))
    if case let .itemsReadForChat(_, updatedChatInfo) = r { return updatedChatInfo }
    throw r.unexpected
}

func apiChatUnread(type: ChatType, id: Int64, unreadChat: Bool) async throws {
    try await sendCommandOkResp(.apiChatUnread(type: type, id: id, unreadChat: unreadChat))
}

func uploadStandaloneFile(user: any UserLike, file: CryptoFile, ctrl: chat_ctrl? = nil) async -> (FileTransferMeta?, String?) {
    let r: APIResult<ChatResponse2> = await chatApiSendCmd(.apiUploadStandaloneFile(userId: user.userId, file: file), ctrl: ctrl)
    if case let .result(.sndStandaloneFileCreated(_, fileTransferMeta)) = r {
        return (fileTransferMeta, nil)
    } else {
        let err = responseError(r.unexpected)
        logger.error("uploadStandaloneFile error: \(err)")
        return (nil, err)
    }
}

func downloadStandaloneFile(user: any UserLike, url: String, file: CryptoFile, ctrl: chat_ctrl? = nil) async -> (RcvFileTransfer?, String?) {
    let r: APIResult<ChatResponse2> = await chatApiSendCmd(.apiDownloadStandaloneFile(userId: user.userId, url: url, file: file), ctrl: ctrl)
    if case let .result(.rcvStandaloneFileCreated(_, rcvFileTransfer)) = r {
        return (rcvFileTransfer, nil)
    } else {
        let err = responseError(r.unexpected)
        logger.error("downloadStandaloneFile error: \(err)")
        return (nil, err)
    }
}

func standaloneFileInfo(url: String, ctrl: chat_ctrl? = nil) async -> MigrationFileLinkData? {
    let r: APIResult<ChatResponse2> = await chatApiSendCmd(.apiStandaloneFileInfo(url: url), ctrl: ctrl)
    if case let .result(.standaloneFileInfo(fileMeta)) = r {
        return fileMeta
    } else {
        logger.error("standaloneFileInfo error: \(responseError(r.unexpected))")
        return nil
    }
}

// Spec: spec/services/files.md#receiveFile
func receiveFile(user: any UserLike, fileId: Int64, userApprovedRelays: Bool = false, auto: Bool = false) async {
    await receiveFiles(
        user: user,
        fileIds: [fileId],
        userApprovedRelays: userApprovedRelays,
        auto: auto
    )
}

func receiveFiles(user: any UserLike, fileIds: [Int64], userApprovedRelays: Bool = false, auto: Bool = false) async {
    var fileIdsToApprove: [Int64] = []
    var srvsToApprove: Set<String> = []
    var otherFileErrs: [APIResult<ChatResponse2>] = []

    for fileId in fileIds {
        let r: APIResult<ChatResponse2> = await chatApiSendCmd(
            .receiveFile(
                fileId: fileId,
                userApprovedRelays: userApprovedRelays || !privacyAskToApproveRelaysGroupDefault.get(),
                encrypted: privacyEncryptLocalFilesGroupDefault.get(),
                inline: nil
            )
        )
        switch r {
        case let .result(.rcvFileAccepted(_, chatItem)):
            await chatItemSimpleUpdate(user, chatItem)
            // TODO when aChatItem added
            //        case let .rcvFileAcceptedSndCancelled(user, aChatItem, _):
            //            await chatItemSimpleUpdate(user, aChatItem)
            //            Task { cleanupFile(aChatItem) }
        case let .error(.error(.fileNotApproved(fileId, unknownServers))):
            fileIdsToApprove.append(fileId)
            srvsToApprove.formUnion(unknownServers)
        default:
            otherFileErrs.append(r)
        }
    }

    if !auto {
        let otherErrsStr = fileErrorStrs(otherFileErrs)
        // If there are not approved files, alert is shown the same way both in case of singular and plural files reception
        if !fileIdsToApprove.isEmpty {
            let srvs = srvsToApprove
                .map { s in
                    if let srv = parseServerAddress(s), !srv.hostnames.isEmpty {
                        srv.hostnames[0]
                    } else {
                        serverHost(s)
                    }
                }
                .sorted()
                .joined(separator: ", ")
            let fIds = fileIdsToApprove
            await MainActor.run {
                showAlert(
                    title: NSLocalizedString("Unknown servers!", comment: "alert title"),
                    message: (
                        String.localizedStringWithFormat(NSLocalizedString("Without Tor or VPN, your IP address will be visible to these XFTP relays: %@.", comment: "alert message"), srvs) +
                        (otherErrsStr != "" ? "\n\n" + String.localizedStringWithFormat(NSLocalizedString("Other file errors:\n%@", comment: "alert message"), otherErrsStr) : "")
                    ),
                    buttonTitle: NSLocalizedString("Download", comment: "alert button"),
                    buttonAction: {
                        Task {
                            logger.debug("apiReceiveFile fileNotApproved alert - in Task")
                            if let user = ChatModel.shared.currentUser {
                                await receiveFiles(user: user, fileIds: fIds, userApprovedRelays: true)
                            }
                        }
                    },
                    cancelButton: true
                )
            }
        } else if otherFileErrs.count == 1 { // If there is a single other error, we differentiate on it
            let errorResponse = otherFileErrs.first!
            switch errorResponse {
            case let .result(.rcvFileAcceptedSndCancelled(_, rcvFileTransfer)):
                logger.debug("receiveFiles error: sender cancelled file transfer \(rcvFileTransfer.fileId)")
                await MainActor.run {
                    showAlert(
                        NSLocalizedString("Cannot receive file", comment: "alert title"),
                        message: NSLocalizedString("Sender cancelled file transfer.", comment: "alert message")
                    )
                }
            case .error(.error(.fileCancelled)), .error(.error(.fileAlreadyReceiving)):
                logger.debug("receiveFiles ignoring FileCancelled or FileAlreadyReceiving error")
            default:
                await MainActor.run {
                    showAlert(
                        NSLocalizedString("Error receiving file", comment: "alert title"),
                        message: responseError(errorResponse.unexpected)
                    )
                }
            }
        } else if otherFileErrs.count > 1 { // If there are multiple other errors, we show general alert
            await MainActor.run {
                showAlert(
                    NSLocalizedString("Error receiving file", comment: "alert title"),
                    message: String.localizedStringWithFormat(NSLocalizedString("File errors:\n%@", comment: "alert message"), otherErrsStr)
                )
            }
        }
    }

    func fileErrorStrs(_ errs: [APIResult<ChatResponse2>]) -> String {
        var errStr = ""
        if errs.count >= 1 {
            errStr = String(describing: errs[0].unexpected)
        }
        if errs.count >= 2 {
            errStr += "\n\(String(describing: errs[1].unexpected))"
        }
        if errs.count > 2 {
            errStr += "\nand \(errs.count - 2) other error(s)"
        }
        return errStr
    }
}

// Spec: spec/services/files.md#cancelFile
func cancelFile(user: User, fileId: Int64) async {
    if let chatItem = await apiCancelFile(fileId: fileId) {
        await chatItemSimpleUpdate(user, chatItem)
        cleanupFile(chatItem)
    }
}

func apiCancelFile(fileId: Int64, ctrl: chat_ctrl? = nil) async -> AChatItem? {
    let r: APIResult<ChatResponse2> = await chatApiSendCmd(.cancelFile(fileId: fileId), ctrl: ctrl)
    switch r {
    case let .result(.sndFileCancelled(_, chatItem, fileTransferMeta, _)) :
        await endFileUploadTask(fileTransferMeta.fileId)
        return chatItem
    case let .result(.rcvFileCancelled(_, chatItem, _)) : return chatItem
    default:
        logger.error("apiCancelFile error: \(responseError(r.unexpected))")
        return nil
    }
}

func setLocalDeviceName(_ displayName: String) throws {
    try sendCommandOkRespSync(.setLocalDeviceName(displayName: displayName))
}

// Spec: spec/architecture.md#connectRemoteCtrl
func connectRemoteCtrl(desktopAddress: String) async throws -> (RemoteCtrlInfo?, CtrlAppInfo, String) {
    let r: ChatResponse2 = try await chatSendCmd(.connectRemoteCtrl(xrcpInvitation: desktopAddress))
    if case let .remoteCtrlConnecting(rc_, ctrlAppInfo, v) = r { return (rc_, ctrlAppInfo, v) }
    throw r.unexpected
}

// Spec: spec/architecture.md#findKnownRemoteCtrl
func findKnownRemoteCtrl() async throws {
    try await sendCommandOkResp(.findKnownRemoteCtrl)
}

func confirmRemoteCtrl(_ rcId: Int64) async throws -> (RemoteCtrlInfo?, CtrlAppInfo, String) {
    let r: ChatResponse2 = try await chatSendCmd(.confirmRemoteCtrl(remoteCtrlId: rcId))
    if case let .remoteCtrlConnecting(rc_, ctrlAppInfo, v) = r { return (rc_, ctrlAppInfo, v) }
    throw r.unexpected
}

func verifyRemoteCtrlSession(_ sessCode: String) async throws -> RemoteCtrlInfo {
    let r: ChatResponse2 = try await chatSendCmd(.verifyRemoteCtrlSession(sessionCode: sessCode))
    if case let .remoteCtrlConnected(rc) = r { return rc }
    throw r.unexpected
}

func listRemoteCtrls() throws -> [RemoteCtrlInfo] {
    let r: ChatResponse2 = try chatSendCmdSync(.listRemoteCtrls)
    if case let .remoteCtrlList(rcInfo) = r { return rcInfo }
    throw r.unexpected
}

func stopRemoteCtrl() async throws {
    try await sendCommandOkResp(.stopRemoteCtrl)
}

func deleteRemoteCtrl(_ rcId: Int64) async throws {
    try await sendCommandOkResp(.deleteRemoteCtrl(remoteCtrlId: rcId))
}

func networkErrorAlert<R>(_ res: APIResult<R>) -> (title: String, message: String?)? {
    if case let .error(e) = res {
        getNetworkErrorAlert(e)
    } else {
        nil
    }
}

func acceptContactRequest(incognito: Bool, contactRequestId: Int64, inProgress: Binding<Bool>? = nil) async {
    await MainActor.run { inProgress?.wrappedValue = true }
    if let contact = await apiAcceptContactRequest(incognito: incognito, contactReqId: contactRequestId) {
        let chat = Chat(chatInfo: ChatInfo.direct(contact: contact), chatItems: [])
        await MainActor.run {
            if contact.contactRequestId != nil { // means contact request was initially created with contact, so we don't need to replace it
                ChatModel.shared.updateContact(contact)
            } else {
                ChatModel.shared.replaceChat(contactRequestChatId(contactRequestId), chat)
            }
            inProgress?.wrappedValue = false
        }
        if contact.sndReady {
            let chatId = chat.id
            DispatchQueue.main.async {
                dismissAllSheets(animated: true) {
                    ItemsModel.shared.loadOpenChat(chatId)
                }
            }
        }
    } else {
        await MainActor.run { inProgress?.wrappedValue = false }
    }
}

func rejectContactRequest(_ contactRequestId: Int64, dismissToChatList: Bool = false) async {
    do {
        let contact_ = try await apiRejectContactRequest(contactReqId: contactRequestId)
        await MainActor.run {
            if let contact = contact_ { // means contact request was initially created with contact, so we need to remove contact chat
                ChatModel.shared.removeChat(contact.id)
            } else {
                ChatModel.shared.removeChat(contactRequestChatId(contactRequestId))
            }
            if dismissToChatList {
                ChatModel.shared.chatId = nil
            }
        }
    } catch let error {
        logger.error("rejectContactRequest: \(responseError(error))")
        await MainActor.run {
            showAlert(
                NSLocalizedString("Error rejecting contact request", comment: "alert title"),
                message: responseError(error)
            )
        }
    }
}

func apiSendCallInvitation(_ contact: Contact, _ callType: CallType) async throws {
    try await sendCommandOkResp(.apiSendCallInvitation(contact: contact, callType: callType))
}

func apiRejectCall(_ contact: Contact) async throws {
    try await sendCommandOkResp(.apiRejectCall(contact: contact))
}

func apiSendCallOffer(_ contact: Contact, _ rtcSession: String, _ rtcIceCandidates: String, media: CallMediaType, capabilities: CallCapabilities) async throws {
    let webRtcSession = WebRTCSession(rtcSession: rtcSession, rtcIceCandidates: rtcIceCandidates)
    let callOffer = WebRTCCallOffer(callType: CallType(media: media, capabilities: capabilities), rtcSession: webRtcSession)
    try await sendCommandOkResp(.apiSendCallOffer(contact: contact, callOffer: callOffer))
}

func apiSendCallAnswer(_ contact: Contact, _ rtcSession: String, _ rtcIceCandidates: String) async throws {
    let answer = WebRTCSession(rtcSession: rtcSession, rtcIceCandidates: rtcIceCandidates)
    try await sendCommandOkResp(.apiSendCallAnswer(contact: contact, answer: answer))
}

func apiSendCallExtraInfo(_ contact: Contact, _ rtcSession: String?, _ rtcIceCandidates: String) async throws {
    let extraInfo = WebRTCExtraInfo(rtcSession: rtcSession, rtcIceCandidates: rtcIceCandidates)
    try await sendCommandOkResp(.apiSendCallExtraInfo(contact: contact, extraInfo: extraInfo))
}

func apiEndCall(_ contact: Contact) async throws {
    try await sendCommandOkResp(.apiEndCall(contact: contact))
}

func apiGetCallInvitationsSync() throws -> [RcvCallInvitation] {
    let r: ChatResponse2 = try chatSendCmdSync(.apiGetCallInvitations)
    if case let .callInvitations(invs) = r { return invs }
    throw r.unexpected
}

func apiGetCallInvitations() async throws -> [RcvCallInvitation] {
    let r: ChatResponse2 = try await chatSendCmd(.apiGetCallInvitations)
    if case let .callInvitations(invs) = r { return invs }
    throw r.unexpected
}

func apiCallStatus(_ contact: Contact, _ status: String) async throws {
    if let callStatus = WebRTCCallStatus.init(rawValue: status) {
        try await sendCommandOkResp(.apiCallStatus(contact: contact, callStatus: callStatus))
    } else {
        logger.debug("apiCallStatus: call status \(status) not used")
    }
}

func markChatRead(_ im: ItemsModel, _ chat: Chat) async {
    do {
        if chat.chatStats.unreadCount > 0 {
            let cInfo = chat.chatInfo
            try await apiChatRead(type: cInfo.chatType, id: cInfo.apiId)
            await MainActor.run {
                withAnimation { ChatModel.shared.markAllChatItemsRead(im, cInfo) }
            }
        }
        if chat.chatStats.unreadChat {
            await markChatUnread(chat, unreadChat: false)
        }
    } catch {
        logger.error("markChatRead apiChatRead error: \(responseError(error))")
    }
}

func markChatUnread(_ chat: Chat, unreadChat: Bool = true) async {
    do {
        let cInfo = chat.chatInfo
        try await apiChatUnread(type: cInfo.chatType, id: cInfo.apiId, unreadChat: unreadChat)
        await MainActor.run {
            withAnimation { ChatModel.shared.markChatUnread(cInfo, unreadChat: unreadChat) }
        }
    } catch {
        logger.error("markChatUnread apiChatUnread error: \(responseError(error))")
    }
}

func markSupportChatRead(_ groupInfo: GroupInfo, _ member: GroupMember) async {
    do {
        if member.supportChatNotRead {
            let (updatedGroupInfo, updatedMember) = try await apiSupportChatRead(type: .group, id: groupInfo.apiId, scope: .memberSupport(groupMemberId_: member.groupMemberId))
            await MainActor.run {
                _ = ChatModel.shared.upsertGroupMember(updatedGroupInfo, updatedMember)
                ChatModel.shared.updateGroup(updatedGroupInfo)
            }
        }
    } catch {
        logger.error("markSupportChatRead apiChatRead error: \(responseError(error))")
    }
}

func apiMarkChatItemsRead(_ im: ItemsModel, _ cInfo: ChatInfo, _ itemIds: [ChatItem.ID], mentionsRead: Int) async {
    do {
        let updatedChatInfo = try await apiChatItemsRead(type: cInfo.chatType, id: cInfo.apiId, scope: cInfo.groupChatScope(), itemIds: itemIds)
        await MainActor.run {
            ChatModel.shared.updateChatInfo(updatedChatInfo)
            ChatModel.shared.markChatItemsRead(im, cInfo, itemIds, mentionsRead)
        }
    } catch {
        logger.error("apiChatItemsRead error: \(responseError(error))")
    }
}

private func sendCommandOkResp(_ cmd: ChatCommand, ctrl: chat_ctrl? = nil) async throws {
    let r: ChatResponse2 = try await chatSendCmd(cmd, ctrl: ctrl)
    if case .cmdOk = r { return }
    throw r.unexpected
}

private func sendCommandOkRespSync(_ cmd: ChatCommand) throws {
    let r: ChatResponse2 = try chatSendCmdSync(cmd)
    if case .cmdOk = r { return }
    throw r.unexpected
}

func apiNewGroup(incognito: Bool, groupProfile: GroupProfile) throws -> GroupInfo {
    let userId = try currentUserId("apiNewGroup")
    let r: ChatResponse2 = try chatSendCmdSync(.apiNewGroup(userId: userId, incognito: incognito, groupProfile: groupProfile))
    if case let .groupCreated(_, groupInfo) = r { return groupInfo }
    throw r.unexpected
}

enum PublicGroupCreationResult {
    case created(GroupInfo, GroupLink, [GroupRelay])
    case creationFailed([AddRelayResult])
}

func apiNewPublicGroup(incognito: Bool, relayIds: [Int64], groupProfile: GroupProfile) async throws -> PublicGroupCreationResult? {
    let userId = try currentUserId("apiNewPublicGroup")
    let r: APIResult<ChatResponse2>? = await chatApiSendCmdWithRetry(.apiNewPublicGroup(userId: userId, incognito: incognito, relayIds: relayIds, groupProfile: groupProfile))
    switch r {
    case let .result(.publicGroupCreated(_, groupInfo, groupLink, groupRelays)):
        return .created(groupInfo, groupLink, groupRelays)
    case let .result(.publicGroupCreationFailed(_, addRelayResults)):
        return .creationFailed(addRelayResults)
    default: if let r { throw r.unexpected } else { return nil }
    }
}

func apiGetGroupRelays(_ groupId: Int64) async -> [GroupRelay] {
    let r: APIResult<ChatResponse2> = await chatApiSendCmd(.apiGetGroupRelays(groupId: groupId))
    if case let .result(.groupRelays(_, _, relays)) = r { return relays }
    return []
}

enum AddGroupRelaysResult {
    case added(GroupInfo, GroupLink, [GroupRelay])
    case addFailed([AddRelayResult])
}

func apiAddGroupRelays(_ groupId: Int64, relayIds: [Int64]) async throws -> AddGroupRelaysResult? {
    let r: APIResult<ChatResponse2>? = await chatApiSendCmdWithRetry(.apiAddGroupRelays(groupId: groupId, relayIds: relayIds))
    switch r {
    case let .result(.groupRelaysAdded(_, groupInfo, groupLink, groupRelays)):
        return .added(groupInfo, groupLink, groupRelays)
    case let .result(.groupRelaysAddFailed(_, addRelayResults)):
        return .addFailed(addRelayResults)
    default: if let r { throw r.unexpected } else { return nil }
    }
}

func apiAddMember(_ groupId: Int64, _ contactId: Int64, _ memberRole: GroupMemberRole) async throws -> GroupMember {
    let r: ChatResponse2 = try await chatSendCmd(.apiAddMember(groupId: groupId, contactId: contactId, memberRole: memberRole))
    if case let .sentGroupInvitation(_, _, _, member) = r { return member }
    throw r.unexpected
}

enum JoinGroupResult {
    case joined(groupInfo: GroupInfo)
    case invitationRemoved
    case groupNotFound
}

func apiJoinGroup(_ groupId: Int64) async throws -> JoinGroupResult? {
    let r: APIResult<ChatResponse2>? = await chatApiSendCmdWithRetry(.apiJoinGroup(groupId: groupId))
    switch r {
    case let .result(.userAcceptedGroupSent(_, groupInfo, _)): return .joined(groupInfo: groupInfo)
    case .error(.errorAgent(.SMP(_, .AUTH))): return .invitationRemoved
    case .error(.errorStore(.groupNotFound)): return .groupNotFound
    default: if let r { throw r.unexpected } else { return nil }
    }
}

func apiAcceptMember(_ groupId: Int64, _ groupMemberId: Int64, _ memberRole: GroupMemberRole) async throws -> (GroupInfo, GroupMember) {
    let r: ChatResponse2 = try await chatSendCmd(.apiAcceptMember(groupId: groupId, groupMemberId: groupMemberId, memberRole: memberRole))
    if case let .memberAccepted(_, groupInfo, member) = r { return (groupInfo, member) }
    throw r.unexpected
}

func apiDeleteMemberSupportChat(_ groupId: Int64, _ groupMemberId: Int64) async throws -> (GroupInfo, GroupMember) {
    let r: ChatResponse2 = try await chatSendCmd(.apiDeleteMemberSupportChat(groupId: groupId, groupMemberId: groupMemberId))
    if case let .memberSupportChatDeleted(_, groupInfo, member) = r { return (groupInfo, member) }
    throw r.unexpected
}

func apiRemoveMembers(_ groupId: Int64, _ memberIds: [Int64], _ withMessages: Bool, notice: LinkNotice? = nil) async throws -> (GroupInfo, [GroupMember]) {
    let r: ChatResponse2 = try await chatSendCmd(.apiRemoveMembers(groupId: groupId, memberIds: memberIds, withMessages: withMessages, notice: notice), bgTask: false)
    if case let .userDeletedMembers(_, updatedGroupInfo, members, _withMessages) = r { return (updatedGroupInfo, members) }
    throw r.unexpected
}

func apiMembersRole(_ groupId: Int64, _ memberIds: [Int64], _ memberRole: GroupMemberRole) async throws -> [GroupMember] {
    let r: ChatResponse2 = try await chatSendCmd(.apiMembersRole(groupId: groupId, memberIds: memberIds, memberRole: memberRole), bgTask: false)
    if case let .membersRoleUser(_, _, members, _) = r { return members }
    throw r.unexpected
}

func apiBlockMembersForAll(_ groupId: Int64, _ memberIds: [Int64], _ blocked: Bool) async throws -> [GroupMember] {
    let r: ChatResponse2 = try await chatSendCmd(.apiBlockMembersForAll(groupId: groupId, memberIds: memberIds, blocked: blocked), bgTask: false)
    if case let .membersBlockedForAllUser(_, _, members, _) = r { return members }
    throw r.unexpected
}

func leaveGroup(_ groupId: Int64) async {
    do {
        let groupInfo = try await apiLeaveGroup(groupId)
        DispatchQueue.main.async { ChatModel.shared.updateGroup(groupInfo) }
    } catch let error {
        logger.error("leaveGroup error: \(responseError(error))")
    }
}

func apiLeaveGroup(_ groupId: Int64) async throws -> GroupInfo {
    let r: ChatResponse2 = try await chatSendCmd(.apiLeaveGroup(groupId: groupId), bgTask: false)
    if case let .leftMemberUser(_, groupInfo) = r { return groupInfo }
    throw r.unexpected
}

// use ChatModel's loadGroupMembers from views
func apiListMembers(_ groupId: Int64) async -> [GroupMember]? {
    let r: APIResult<ChatResponse2> = await chatApiSendCmd(.apiListMembers(groupId: groupId))
    if case let .result(.groupMembers(_, group)) = r { return group.members }
    return nil
}

func filterMembersToAdd(_ ms: [GMember]) -> [Contact] {
    let memberContactIds = ms.compactMap{ m in m.wrapped.memberCurrent ? m.wrapped.memberContactId : nil }
    return ChatModel.shared.chats
        .compactMap{ c in c.chatInfo.sendMsgEnabled ? c.chatInfo.contact : nil }
        .filter{ c in !c.sendMsgToConnect && !memberContactIds.contains(c.apiId) }
        .sorted{ $0.displayName.lowercased() < $1.displayName.lowercased() }
}

func apiUpdateGroup(_ groupId: Int64, _ groupProfile: GroupProfile) async throws -> GroupInfo {
    let r: ChatResponse2 = try await chatSendCmd(.apiUpdateGroupProfile(groupId: groupId, groupProfile: groupProfile))
    if case let .groupUpdated(_, toGroup) = r { return toGroup }
    throw r.unexpected
}

func apiSetPublicGroupAccess(_ groupId: Int64, access: PublicGroupAccess) async throws -> GroupInfo {
    let r: APIResult<ChatResponse2> = await chatApiSendCmd(.apiSetPublicGroupAccess(groupId: groupId, access: access))
    if case let .result(.groupUpdated(_, toGroup)) = r { return toGroup }
    await showSetSimplexNameError(r, isChannel: true)
    throw r.unexpected
}

func apiCreateGroupLink(_ groupId: Int64, memberRole: GroupMemberRole = .member) async throws -> GroupLink? {
    let r: APIResult<ChatResponse2>? = await chatApiSendCmdWithRetry(.apiCreateGroupLink(groupId: groupId, memberRole: memberRole))
    if case let .result(.groupLinkCreated(_, _, groupLink)) = r { return groupLink }
    if case let .error(.errorAgent(.NOTICE(server, preset, expires))) = r {
        showClientNotice(server, preset, expires)
        return nil
    }
    if let r { throw r.unexpected } else { return nil }
}

func apiGroupLinkMemberRole(_ groupId: Int64, memberRole: GroupMemberRole = .member) async throws -> GroupLink {
    let r: ChatResponse2 = try await chatSendCmd(.apiGroupLinkMemberRole(groupId: groupId, memberRole: memberRole))
    if case let .groupLink(_, _, groupLink) = r { return groupLink }
    throw r.unexpected
}

func apiDeleteGroupLink(_ groupId: Int64) async throws {
    let r: APIResult<ChatResponse2>? = await chatApiSendCmdWithRetry(.apiDeleteGroupLink(groupId: groupId))
    if case .result(.groupLinkDeleted) = r { return }
    if let r { throw r.unexpected }
}

func apiGetGroupLink(_ groupId: Int64) throws -> GroupLink? {
    let r: APIResult<ChatResponse2> = chatApiSendCmdSync(.apiGetGroupLink(groupId: groupId))
    switch r {
    case let .result(.groupLink(_, _, groupLink)):
        return groupLink
    case .error(.errorStore(storeError: .groupLinkNotFound)):
        return nil
    default: throw r.unexpected
    }
}

func apiAddGroupShortLink(_ groupId: Int64) async throws -> GroupLink? {
    let r: APIResult<ChatResponse2>? = await chatApiSendCmdWithRetry(.apiAddGroupShortLink(groupId: groupId))
    if case let .result(.groupLink(_, _, groupLink)) = r { return groupLink }
    if let r { throw r.unexpected } else { return nil }
}

func apiCreateMemberContact(_ groupId: Int64, _ groupMemberId: Int64) async throws -> Contact {
    let r: ChatResponse2 = try await chatSendCmd(.apiCreateMemberContact(groupId: groupId, groupMemberId: groupMemberId))
    if case let .newMemberContact(_, contact, _, _) = r { return contact }
    throw r.unexpected
}

func apiSendMemberContactInvitation(_ contactId: Int64, _ msg: MsgContent) async throws -> Contact {
    let r: ChatResponse2 = try await chatSendCmd(.apiSendMemberContactInvitation(contactId: contactId, msg: msg), bgDelay: msgDelay)
    if case let .newMemberContactSentInv(_, contact, _, _) = r { return contact }
    throw r.unexpected
}

func apiAcceptMemberContact(contactId: Int64) async -> Contact? {
    let r: APIResult<ChatResponse2>? = await chatApiSendCmdWithRetry(.apiAcceptMemberContact(contactId: contactId))
    if case let .result(.memberContactAccepted(_, contact)) = r { return contact }
    if let r { await apiConnectResponseAlert(r) }
    return nil
}

func acceptMemberContact(contactId: Int64, inProgress: Binding<Bool>? = nil) async {
    await MainActor.run { inProgress?.wrappedValue = true }
    if let contact = await apiAcceptMemberContact(contactId: contactId) {
        await MainActor.run {
            ChatModel.shared.updateContact(contact)
            inProgress?.wrappedValue = false
        }
        if contact.sndReady {
            DispatchQueue.main.async {
                dismissAllSheets(animated: true) {
                    ItemsModel.shared.loadOpenChat(contact.id)
                }
            }
        }
    } else {
        await MainActor.run { inProgress?.wrappedValue = false }
    }
}

func apiGetVersion() throws -> CoreVersionInfo {
    let r: ChatResponse2 = try chatSendCmdSync(.showVersion)
    if case let .versionInfo(info, _, _) = r { return info }
    throw r.unexpected
}

func getAgentSubsTotal() async throws -> (SMPServerSubs, Bool) {
    let userId = try currentUserId("getAgentSubsTotal")
    let r: ChatResponse2 = try await chatSendCmd(.getAgentSubsTotal(userId: userId), log: false)
    if case let .agentSubsTotal(_, subsTotal, hasSession) = r { return (subsTotal, hasSession) }
    logger.error("getAgentSubsTotal error: \(String(describing: r))")
    throw r.unexpected
}

func getAgentServersSummary() throws -> PresentedServersSummary {
    let userId = try currentUserId("getAgentServersSummary")
    let r: ChatResponse2 = try chatSendCmdSync(.getAgentServersSummary(userId: userId), log: false)
    if case let .agentServersSummary(_, serversSummary) = r { return serversSummary }
    logger.error("getAgentServersSummary error: \(String(describing: r))")
    throw r.unexpected
}

func resetAgentServersStats() async throws {
    try await sendCommandOkResp(.resetAgentServersStats)
}

// log: false because the code is a bearer secret until it is redeemed - it is in the command.
// nil when the user cancels the retry alert.
func apiRedeemBadgeCode(_ userId: Int64, _ code: String) async throws -> (user: User, newBadge: Bool, badgeState: BadgeState?)? {
    let r: APIResult<ChatResponse2>? = await chatApiSendCmdWithRetry(.apiRedeemBadgeCode(userId: userId, code: code), log: false)
    guard let r else { return nil }
    // redeemedBadge is dropped: the user's profile carries what is shown
    if case let .result(.badgeRedeemed(user, _, newBadge, badgeState)) = r { return (user, newBadge, badgeState) }
    throw r.unexpected
}

// a refusal is thrown, as BREServiceError with the code
enum BadgePurchaseResult {
    case held(user: UserRef, badgeState: BadgeState?, storePurchases: [OpenStorePurchase])
    case credited(user: User, badgeState: BadgeState?)
    // listed, and no record here has it: another device's purchase on the same Apple ID
    case notRecorded
}

// log: false because a store receipt is a bearer secret, like a badge code - it is in the command.
func apiPurchaseBadge(_ userId: Int64, _ echoedInvoiceId: String?, origin: StoreReceiptOrigin, _ payment: ServicePayment) async throws -> BadgePurchaseResult {
    let r: ChatResponse2 = try await chatSendCmd(.apiPurchaseBadge(userId: userId, echoedInvoiceId: echoedInvoiceId, origin: origin, payment: payment), log: false)
    switch r {
    case let .badgeState(user, badgeState, storePurchases): return .held(user: user, badgeState: badgeState, storePurchases: storePurchases ?? [])
    case let .badgeRedeemed(user, _, _, badgeState): return .credited(user: user, badgeState: badgeState)
    case .storeReceiptNotRecorded: return .notRecorded
    default: throw r.unexpected
    }
}

// the device store's view of a subscription it charges, which changes what is shown and alerted, and retires its badge once ended
func apiSetBadgeSubscriptionStatus(_ status: BadgeSubscriptionState, _ payment: ServicePayment) async throws {
    let r: ChatResponse2 = try await chatSendCmd(.apiSetBadgeSubscriptionStatus(status: status, payment: payment), log: false)
    if case .cmdOk = r { return }
    throw r.unexpected
}

func apiCreateBadgeInvoice(_ userId: Int64) async throws -> String {
    let r: ChatResponse2 = try await chatSendCmd(.apiCreateBadgeInvoice(userId: userId))
    if case let .badgeInvoice(_, invoiceId) = r { return invoiceId }
    throw r.unexpected
}

// localized where the user can act on it; otherwise the error itself, so a screenshot says what happened
func redeemErrorText(_ error: Error, purchase: Bool) -> String {
    if case let .error(.badgeRedeemError(e)) = error as? ChatError {
        switch e {
        case .invalidCode: return NSLocalizedString("This code is not valid.", comment: "alert message")
        case .invalidReceipt: break
        case .serviceNotConfigured:
            return purchase
                ? NSLocalizedString("This app version cannot buy badges.", comment: "alert message")
                : NSLocalizedString("This app version cannot redeem badge codes.", comment: "alert message")
        case .badgeActive:
            return NSLocalizedString("This profile already has a badge.", comment: "alert message")
        case .storePurchaseOpen:
            return purchase
                ? NSLocalizedString("A store purchase is being added to this profile.", comment: "alert message")
                : NSLocalizedString("A purchase is being added to this profile. Try again later.", comment: "alert message")
        case let .serviceError(code): if let text = badgeServiceErrorText(code) { return text }
        case let .invalidResponse(message):
            return String.localizedStringWithFormat(NSLocalizedString("The badge service sent an unexpected response: %@", comment: "alert message"), message)
        case .unknownKeyIndex, .credentialNotVerified: return NSLocalizedString("This app version cannot verify this badge. Please update the app.", comment: "alert message")
        }
    }
    if case .subscribedBefore? = error as? BadgeStoreError {
        return NSLocalizedString("Subscribed on another profile.", comment: "alert message")
    }
    if let e = error as? Product.PurchaseError {
        switch e {
        case .productUnavailable: return NSLocalizedString("This badge is not on sale.", comment: "alert message")
        case .purchaseNotAllowed: return NSLocalizedString("Purchases are off on this device.", comment: "alert message")
        default: break
        }
    }
    if let e = error as? StoreKitError {
        switch e {
        case .networkError: return NSLocalizedString("The store could not be reached.", comment: "alert message")
        case .notAvailableInStorefront: return NSLocalizedString("This badge is not on sale.", comment: "alert message")
        default: break
        }
    }
    return String.localizedStringWithFormat(NSLocalizedString("Error: %@", comment: "alert message"), responseError(error))
}

func apiGetBadgeState(_ userId: Int64) async throws -> (badgeState: BadgeState?, storePurchases: [OpenStorePurchase]) {
    let r: ChatResponse2 = try await chatSendCmd(.apiGetBadgeState(userId: userId))
    if case let .badgeState(_, badgeState, storePurchases) = r { return (badgeState, storePurchases ?? []) }
    throw r.unexpected
}

func apiGetBadgeStateSync(_ userId: Int64) throws -> (badgeState: BadgeState?, storePurchases: [OpenStorePurchase]) {
    let r: ChatResponse2 = try chatSendCmdSync(.apiGetBadgeState(userId: userId))
    if case let .badgeState(_, badgeState, storePurchases) = r { return (badgeState, storePurchases ?? []) }
    throw r.unexpected
}

func apiGetBadgeLedger(_ userId: Int64, _ badgePurchaseId: Int64) async throws -> [StatementEntry] {
    let r: ChatResponse2 = try await chatSendCmd(.apiGetBadgeLedger(userId: userId, badgePurchaseId: badgePurchaseId))
    if case let .badgeLedger(_, badgeLedger) = r { return badgeLedger }
    throw r.unexpected
}

func apiGetWallet(_ userId: Int64) async throws -> WalletInfo? {
    let r: APIResult<ChatResponse2> = await chatApiSendCmd(.apiGetWallet(userId: userId))
    switch r {
    case let .result(.wallet(_, walletInfo)): return walletInfo
    case .error(.errorStore(storeError: .walletNotFound)): return nil
    default: throw r.unexpected
    }
}

func apiCreateWallet() async throws -> WalletInfo {
    let r: ChatResponse2 = try await chatSendCmd(.apiCreateWallet)
    if case let .wallet(_, walletInfo) = r { return walletInfo }
    throw r.unexpected
}

func apiExportWalletMnemonic() async throws -> String {
    let r: ChatResponse2 = try await chatSendCmd(.apiExportWalletMnemonic, log: false)
    if case let .walletMnemonic(_, mnemonic) = r { return mnemonic }
    throw r.unexpected
}

func apiCheckNameCode(_ userId: Int64, _ code: String) async throws -> CheckedNameCode {
    let r: ChatResponse2 = try await chatSendCmd(.apiCheckNameCode(userId: userId, code: code))
    switch r {
    case let .nameCodeCheck(_, check): return .prepaid(check: check)
    case let .nameMoveCheck(_, check): return .owner(check: check)
    default: throw r.unexpected
    }
}

func apiSearchName(_ userId: Int64, _ name: String) async throws -> NameSearch {
    let r: ChatResponse2 = try await chatSendCmd(.apiSearchName(userId: userId, name: name))
    if case let .nameSearch(_, nameSearch) = r { return nameSearch }
    throw r.unexpected
}

func apiNameOpensChat(_ userId: Int64, _ name: String, _ opens: NameOpens) async -> Bool {
    let target: String
    switch opens {
    case .address: target = "@\(name)"
    case .channel: target = "#\(name)"
    case .channelDeleted, .nothing: return false
    }
    let r: APIResult<ChatResponse1> = await chatApiSendCmd(.apiConnectPlan(userId: userId, connLink: target, resolveMode: .unknown, linkOwnerSig: nil))
    switch (r, opens) {
    case (.result(.connectionPlan(_, _, _, _, .contactAddress(.ownLink, _))), .address): return true
    case let (.result(.connectionPlan(_, _, _, _, .groupLink(.ownLink(groupInfo), _))), .channel(groupId)): return groupInfo.groupId == groupId
    default: return false
    }
}

func apiCreateNameOrder(_ userId: Int64, _ name: String, _ opens: NameOpens, _ code: String?) async throws -> NameOrder {
    try await nameOrderResult(.apiCreateNameOrder(userId: userId, name: name, opens: opens, code: code)).nameOrder
}

func apiRegisterNameWithCode(_ userId: Int64, _ nameOrderId: Int64, _ termsHash: String) async throws -> NameOrder {
    try await nameOrderResult(.apiRegisterNameWithCode(userId: userId, nameOrderId: nameOrderId, termsHash: termsHash)).nameOrder
}

func apiPayNameInBrowser(_ userId: Int64, _ nameOrderId: Int64, _ termsHash: String) async throws -> (nameOrder: NameOrder, browserOrder: String) {
    let r: ChatResponse2 = try await chatSendCmd(.apiPayNameInBrowser(userId: userId, nameOrderId: nameOrderId, termsHash: termsHash), log: false)
    if case let .nameBrowserOrder(_, nameOrder, browserOrder) = r { return (nameOrder, browserOrder) }
    throw r.unexpected
}

func apiDeleteNameOrder(_ userId: Int64, _ nameOrderId: Int64) async throws {
    let r: ChatResponse2 = try await chatSendCmd(.apiDeleteNameOrder(userId: userId, nameOrderId: nameOrderId))
    if case .cmdOk = r { return }
    throw r.unexpected
}

func apiGetNameTerms(_ userId: Int64, _ name: String) async throws -> NameTermsText {
    let r: ChatResponse2 = try await chatSendCmd(.apiGetNameTerms(userId: userId, name: name))
    if case let .nameTerms(_, termsOfName) = r { return termsOfName }
    throw r.unexpected
}

func apiSelectOrderName(_ userId: Int64, _ nameOrderId: Int64, _ name: String, _ opens: NameOpens, _ termsHash: String) async throws -> NameOrder {
    try await nameOrderResult(.apiSelectOrderName(userId: userId, nameOrderId: nameOrderId, name: name, opens: opens, termsHash: termsHash)).nameOrder
}

func apiSignNameOrder(_ userId: Int64, _ nameOrderId: Int64, _ termsHash: String) async throws -> NameOrder {
    try await nameOrderResult(.apiSignNameOrder(userId: userId, nameOrderId: nameOrderId, termsHash: termsHash)).nameOrder
}

func apiRemoveOrderName(_ userId: Int64, _ nameOrderId: Int64) async throws -> (user: User, nameOrder: NameOrder) {
    try await nameOrderResult(.apiRemoveOrderName(userId: userId, nameOrderId: nameOrderId))
}

func apiMoveName(_ userId: Int64, _ code: String, _ termsHash: String) async throws -> NameOrder {
    try await nameOrderResult(.apiMoveName(userId: userId, code: code, termsHash: termsHash)).nameOrder
}

private func nameOrderResult(_ cmd: ChatCommand) async throws -> (user: User, nameOrder: NameOrder) {
    let r: ChatResponse2 = try await chatSendCmd(cmd)
    if case let .nameOrder(user, nameOrder) = r { return (user, nameOrder) }
    throw r.unexpected
}

func apiGetNameOrders(_ userId: Int64) async throws -> (nameOrders: [NameOrder], wordsShown: Bool) {
    let r: ChatResponse2 = try await chatSendCmd(.apiGetNameOrders(userId: userId))
    if case let .nameOrders(_, nameOrders, wordsShown) = r { return (nameOrders, wordsShown) }
    throw r.unexpected
}

func nameErrorText(_ error: Error) -> String {
    if case let .error(.nameOrderError(e)) = error as? ChatError {
        switch e {
        case .serviceNotConfigured: return NSLocalizedString("This app has no SimpleX names service set up.", comment: "alert message")
        case .hiddenProfile: return NSLocalizedString("A hidden profile cannot register a name.", comment: "alert message")
        case .nameNotOrderable: return NSLocalizedString("This name cannot be registered.", comment: "alert message")
        case .noAddressLink: return NSLocalizedString("Add a short link to your address first.", comment: "alert message")
        case .invalidCode: return NSLocalizedString("This is not a name code.", comment: "alert message")
        case let .codeNotUsable(state): return nameCodeStateText(state)
        case let .codeNotCovering(minLength): return String.localizedStringWithFormat(NSLocalizedString("This code is for names of %d or more characters.", comment: "alert message"), minLength)
        case .termsNotCurrent: return NSLocalizedString("The conditions changed. Search the name again.", comment: "alert message")
        case .deploymentNotPinned: return NSLocalizedString("The service uses a registry this app does not know. Update the app.", comment: "alert message")
        case .orderNotDraft: return NSLocalizedString("This order is placed already.", comment: "alert message")
        case .orderNotTaken: return NSLocalizedString("This order's name was not taken.", comment: "alert message")
        case .nameNotShown: return NSLocalizedString("This name is not shown on your address.", comment: "alert message")
        case .orderNotPaidInBrowser: return NSLocalizedString("This order is paid with a code.", comment: "alert message")
        case .orderPaid: return NSLocalizedString("This order is paid. It completes without the app.", comment: "alert message")
        case .signatureNotAsked: return NSLocalizedString("These conditions are no longer the ones to accept. Open the order again.", comment: "alert message")
        case .nameCodeHoldsNoName: return NSLocalizedString("This name key holds no registered name.", comment: "alert message")
        case .nameOpensNoOwnChat: return NSLocalizedString("Set your address or channel on the name at simplex.domains first. Saved links reach the app within a few minutes.", comment: "alert message")
        case .notPublicChannel: return NSLocalizedString("A name opens only a public channel you own.", comment: "alert message")
        case let .serviceRefused(refusal, _): return nameRefusalText(refusal)
        case let .invalidResponse(message): return String.localizedStringWithFormat(NSLocalizedString("Invalid service response: %@", comment: "alert message"), message)
        }
    }
    return String.localizedStringWithFormat(NSLocalizedString("Error: %@", comment: "alert message"), responseError(error))
}

func nameCodeStateText(_ state: NameCodeState) -> String {
    switch state {
    case .unused: NSLocalizedString("This code is not used yet.", comment: "name code state")
    case .reserved: NSLocalizedString("This code is held by another order.", comment: "name code state")
    case .used: NSLocalizedString("This code was used already.", comment: "name code state")
    case .revoked: NSLocalizedString("This code was revoked.", comment: "name code state")
    case .expired: NSLocalizedString("This code has expired.", comment: "name code state")
    case .unpaid: NSLocalizedString("This code is not paid yet.", comment: "name code state")
    case let .unknown(s): String.localizedStringWithFormat(NSLocalizedString("This code cannot be used now: %@.", comment: "name code state"), s)
    }
}

func nameRefusalText(_ refusal: String) -> String {
    switch refusal {
    case "code_invalid": NSLocalizedString("This is not a name code.", comment: "alert message")
    case "code_used": nameCodeStateText(.used)
    case "code_reserved": nameCodeStateText(.reserved)
    case "code_expired": nameCodeStateText(.expired)
    case "code_not_covering": NSLocalizedString("This code does not cover this name.", comment: "alert message")
    case "payment_pending": nameCodeStateText(.unpaid)
    case "name_taken": NSLocalizedString("This name is taken.", comment: "alert message")
    case "invalid_name": NSLocalizedString("This name cannot be registered.", comment: "alert message")
    case "invalid_link": NSLocalizedString("Add a short link to your address first.", comment: "alert message")
    case "terms_changed": NSLocalizedString("The conditions changed. Search the name again.", comment: "alert message")
    case "rate_limited": NSLocalizedString("Too many requests. Try again in a minute.", comment: "alert message")
    case "owned_by_other": NSLocalizedString("The name is registered, and the name lookup gives it another owner.", comment: "alert message")
    default: String.localizedStringWithFormat(NSLocalizedString("The service refused the order: %@", comment: "alert message"), refusal)
    }
}

func notRegisteredText(_ reason: NotRegisteredReason) -> String {
    switch reason {
    case let .failed(failReason):
        switch failReason {
        case "registryRefused": NSLocalizedString("the registry refused it", comment: "name not registered reason")
        case "signatureRefused": NSLocalizedString("the registry refused its signature", comment: "name not registered reason")
        case "monthEnded": NSLocalizedString("the order expired", comment: "name not registered reason")
        default: failReason
        }
    case .closed: NSLocalizedString("the order ended", comment: "name not registered reason")
    }
}

func apiAckBadgeAlert(_ userId: Int64, _ badgePurchaseId: Int64, _ alertKind: BadgeAlertKind, snooze: Bool, episode: String) async throws -> BadgeState? {
    let r: ChatResponse2 = try await chatSendCmd(.apiAckBadgeAlert(userId: userId, badgePurchaseId: badgePurchaseId, alertKind: alertKind, snooze: snooze, episode: episode))
    if case let .badgeState(_, badgeState, _) = r { return badgeState }
    throw r.unexpected
}

// An API call and not a stored flag: the ack is kept on the purchase in core, which then stops
// raising this occurrence on every pass and across restarts, or until a snooze lapses.
func ackBadgeAlert(snooze: Bool) async {
    let badgeModel = BadgeModel.shared
    guard let userId = badgeModel.userId, let purchaseId = badgeModel.badgeState?.badgePurchaseId, let alert = badgeModel.alert else { return }
    do {
        let badgeState = try await apiAckBadgeAlert(userId, purchaseId, alert.kind, snooze: snooze, episode: alert.episode)
        await MainActor.run { badgeModel.set(userId: userId, badgeState: badgeState) }
    } catch let error {
        logger.error("ackBadgeAlert: \(responseError(error))")
    }
}

private func currentUserId(_ funcName: String) throws -> Int64 {
    if let userId = ChatModel.shared.currentUser?.userId {
        return userId
    }
    throw RuntimeError("\(funcName): no current user")
}

func initializeChat(start: Bool, confirmStart: Bool = false, dbKey: String? = nil, refreshInvitations: Bool = true, confirmMigrations: MigrationConfirmation? = nil) throws {
    logger.debug("initializeChat")
    let m = ChatModel.shared
    m.ctrlInitInProgress = true
    defer { m.ctrlInitInProgress = false }
    (m.chatDbEncrypted, m.chatDbStatus) = chatMigrateInit(dbKey, confirmMigrations: confirmMigrations)
    if  m.chatDbStatus != .ok { return }
    NetworkObserver.shared.restartMonitor()
    // If we migrated successfully means previous re-encryption process on database level finished successfully too
    if encryptionStartedDefault.get() {
        encryptionStartedDefault.set(false)
    }
    try apiSetAppFilePaths(filesFolder: getAppFilesDirectory().path, tempFolder: getTempFilesDirectory().path, assetsFolder: getWallpaperDirectory().deletingLastPathComponent().path)
    try apiSetEncryptLocalFiles(privacyEncryptLocalFilesGroupDefault.get())
    m.chatInitialized = true
    m.currentUser = try apiGetActiveUser()
    m.conditions = try getServerOperatorsSync()
    if shouldImportAppSettingsDefault.get() {
        do {
            let appSettings = try apiGetAppSettings(settings: AppSettings.current.prepareForExport())
            appSettings.importIntoApp()
            shouldImportAppSettingsDefault.set(false)
        } catch {
            logger.error("Error while importing app settings: \(error)")
        }
    }
    if m.currentUser == nil {
        onboardingStageDefault.set(.step1_SimpleXInfo)
        privacyDeliveryReceiptsSet.set(true)
        m.onboardingStage = .step1_SimpleXInfo
    } else if confirmStart {
        showStartChatAfterRestartAlert { start in
            do {
                if start { AppChatState.shared.set(.active) }
                try chatInitialized(start: start, refreshInvitations: refreshInvitations)
            } catch let error {
                logger.error("ChatInitialized error: \(error)")
            }
        }
    } else {
        try chatInitialized(start: start, refreshInvitations: refreshInvitations)
    }
}

func showStartChatAfterRestartAlert(result: @escaping (_ start: Bool) -> Void) {
    AlertManager.shared.showAlert(Alert(
        title: Text("Start chat?"),
        message: Text("Chat is stopped. If you already used this database on another device, you should transfer it back before starting chat."),
        primaryButton: .default(Text("Ok")) {
            result(true)
        },
        secondaryButton: .cancel {
            result(false)
        }
    ))
}

private func chatInitialized(start: Bool, refreshInvitations: Bool) throws {
    let m = ChatModel.shared
    if m.currentUser == nil { return }
    if start {
        try startChat(refreshInvitations: refreshInvitations)
    } else {
        m.chatRunning = false
        try getUserChatData()
        NtfManager.shared.setNtfBadgeCount(m.totalUnreadCountForAllUsers())
        m.onboardingStage = onboardingStageDefault.get()
    }
}

// Spec: spec/architecture.md#startChat
func startChat(refreshInvitations: Bool = true, onboarding: Bool = false) throws {
    logger.debug("startChat")
    let m = ChatModel.shared
    try setNetworkConfig(getNetCfg())
    let chatRunning = try apiCheckChatRunning()
    m.users = try listUsers()
    if !chatRunning {
        try getUserChatData()
        NtfManager.shared.setNtfBadgeCount(m.totalUnreadCountForAllUsers())
        if (refreshInvitations) {
            Task { try await refreshCallInvitations() }
        }
        (m.savedToken, m.tokenStatus, m.notificationMode, m.notificationServer) = apiGetNtfToken()
        _ = try apiStartChat()
        // deviceToken is set when AppDelegate.application(didRegisterForRemoteNotificationsWithDeviceToken:) is called,
        // when it is called before startChat
        if let token = m.deviceToken {
            registerToken(token: token)
        }
        if !onboarding {
            withAnimation {
                let savedOnboardingStage = onboardingStageDefault.get()
                m.onboardingStage = [.step1_SimpleXInfo, .step2_CreateProfile].contains(savedOnboardingStage) && m.users.count == 1
                ? .step4_NetworkCommitments
                : savedOnboardingStage
                if m.onboardingStage == .onboardingComplete && !privacyDeliveryReceiptsSet.get() {
                    m.setDeliveryReceipts = true
                }
            }
        }
    }
    ChatReceiver.shared.start()
    m.chatRunning = true
    chatLastStartGroupDefault.set(Date.now)
    Task { await BadgeStore.shared.presentUnfinished() }
    if shouldDeleteDatabaseBackupsDefault.get() {
        deleteDatabaseBackups()
        shouldDeleteDatabaseBackupsDefault.set(false)
    }
}

func startChatWithTemporaryDatabase(ctrl: chat_ctrl) throws -> User? {
    logger.debug("startChatWithTemporaryDatabase")
    let migrationActiveUser = try? apiGetActiveUser(ctrl: ctrl) ?? apiCreateActiveUser(Profile(displayName: "Temp", fullName: ""), ctrl: ctrl)
    try setNetworkConfig(getNetCfg(), ctrl: ctrl)
    try apiSetAppFilePaths(filesFolder: getMigrationTempFilesDirectory().path, tempFolder: getMigrationTempFilesDirectory().path, assetsFolder: getWallpaperDirectory().deletingLastPathComponent().path, ctrl: ctrl)
    _ = try apiStartChat(ctrl: ctrl)
    return migrationActiveUser
}

func changeActiveUser(_ userId: Int64, viewPwd: String?) {
    do {
        try changeActiveUser_(userId, viewPwd: viewPwd)
    } catch let error {
        logger.error("Unable to set active user: \(responseError(error))")
    }
}

private func changeActiveUser_(_ userId: Int64, viewPwd: String?) throws {
    let m = ChatModel.shared
    m.currentUser = try apiSetActiveUser(userId, viewPwd: viewPwd)
    m.users = try listUsers()
    try getUserChatData()
    Task { await BadgeStore.shared.presentUnfinished() }
}

func changeActiveUserAsync_(_ userId: Int64?, viewPwd: String?, keepingChatId: String? = nil) async throws {
    let currentUser = if let userId = userId {
        try await apiSetActiveUserAsync(userId, viewPwd: viewPwd)
    } else {
        try apiGetActiveUser()
    }
    let users = try await listUsersAsync()
    await MainActor.run {
        let m = ChatModel.shared
        m.currentUser = currentUser
        m.users = users
    }
    try await getUserChatDataAsync(keepingChatId: keepingChatId)
    Task { await BadgeStore.shared.presentUnfinished() }
    await MainActor.run {
        if let currentUser = currentUser, var (_, invitation) = ChatModel.shared.callInvitations.first(where: { _, inv in inv.user.userId == userId }) {
            invitation.user = currentUser
            activateCall(invitation)
        }
    }
}

func getUserChatData() throws {
    let m = ChatModel.shared
    m.userAddress = try apiGetUserAddress()
    m.chatItemTTL = try getChatItemTTL()
    let chats = try apiGetChats()
    let tags = try apiGetChatTags()
    m.updateChats(chats)
    let tm = ChatTagsModel.shared
    tm.activeFilter = nil
    tm.userTags = tags
    tm.updateChatTags(m.chats)
    loadBadgeState()
}

// Not thrown: a failed badge read must not stop the app starting, and the model is left alone
// rather than set to nil, which would read as "no badge".
private func loadBadgeState() {
    do {
        let userId = try currentUserId("loadBadgeState")
        let (badgeState, storePurchases) = try apiGetBadgeStateSync(userId)
        BadgeModel.shared.set(userId: userId, badgeState: badgeState)
        BadgeStore.shared.setStorePurchases(userId, storePurchases)
    } catch let error {
        logger.error("loadBadgeState: \(responseError(error))")
    }
}

func loadBadgeStateAsync(_ userId: Int64) async {
    do {
        let (badgeState, storePurchases) = try await apiGetBadgeState(userId)
        await MainActor.run {
            BadgeModel.shared.set(userId: userId, badgeState: badgeState)
            BadgeStore.shared.setStorePurchases(userId, storePurchases)
        }
    } catch let error {
        logger.error("loadBadgeState: \(responseError(error))")
    }
}

func loadCurrentBadgeState() async {
    if let userId = await MainActor.run(body: { ChatModel.shared.currentUser?.userId }) {
        await loadBadgeStateAsync(userId)
    }
}

private func getUserChatDataAsync(keepingChatId: String?) async throws {
    let m = ChatModel.shared
    let tm = ChatTagsModel.shared
    if let userId = m.currentUser?.userId {
        let userAddress = try await apiGetUserAddressAsync()
        let chatItemTTL = try await getChatItemTTLAsync()
        let chats = try await apiGetChatsAsync()
        let tags = try await apiGetChatTagsAsync()
        await MainActor.run {
            m.userAddress = userAddress
            m.chatItemTTL = chatItemTTL
            m.updateChats(chats, keepingChatId: keepingChatId)
            tm.activeFilter = nil
            tm.userTags = tags
            tm.updateChatTags(m.chats)
        }
        await loadBadgeStateAsync(userId)
    } else {
        await MainActor.run {
            m.userAddress = nil
            m.updateChats([])
            tm.activeFilter = nil
            tm.userTags = []
            tm.presetTags = [:]
        }
    }
}

// Spec: spec/architecture.md#ChatReceiver
class ChatReceiver {
    private var receiveLoop: Task<Void, Never>?
    private var receiveMessages = true
    private var _lastMsgTime = Date.now

    var messagesChannel: ((APIResult<ChatEvent>) -> Void)? = nil

    static let shared = ChatReceiver()

    var lastMsgTime: Date { get { _lastMsgTime } }

    func start() {
        logger.debug("ChatReceiver.start")
        receiveMessages = true
        _lastMsgTime = .now
        if receiveLoop != nil { return }
        receiveLoop = Task { await receiveMsgLoop() }
    }

    func receiveMsgLoop() async {
        while self.receiveMessages {
            if let msg = await chatRecvMsg() {
                self._lastMsgTime = .now
                Task { await TerminalItems.shared.addResult(msg) }
                switch msg {
                case let .result(evt): await processReceivedMsg(evt)
                case let .error(err): logger.debug("chatRecvMsg error: \(responseError(err))")
                case let .invalid(type, json): logger.debug("chatRecvMsg event: * \(type) \(dataToString(json))")
                }
                if let messagesChannel {
                    messagesChannel(msg)
                }
            }
            _ = try? await Task.sleep(nanoseconds: 7_500_000)
        }
    }

    func stop() {
        logger.debug("ChatReceiver.stop")
        receiveMessages = false
        receiveLoop?.cancel()
        receiveLoop = nil
    }
}

// Spec: spec/api.md#processReceivedMsg
func processReceivedMsg(_ res: ChatEvent) async {
    let m = ChatModel.shared
    logger.debug("processReceivedMsg: \(res.responseType)")
    switch res {
    case let .contactDeletedByContact(user, contact):
        if active(user) && contact.directOrUsed {
            await MainActor.run {
                m.updateContact(contact)
            }
        }
    case let .contactConnected(user, contact, _):
        if active(user) && contact.directOrUsed {
            await MainActor.run {
                m.updateContact(contact)
                if let conn = contact.activeConn {
                    m.replaceConnReqView(conn.id, contact.id)
                    m.removeChat(conn.id)
                }
                if contact.id == m.chatId, let conn = contact.activeConn {
                    m.chatAgentConnId = conn.agentConnId
                    m.chatSubStatus = .active
                }
            }
        }
        if contact.directOrUsed {
            NtfManager.shared.notifyContactConnected(user, contact)
        }
    case let .contactConnecting(user, contact):
        if active(user) && contact.directOrUsed {
            await MainActor.run {
                m.updateContact(contact)
                if let conn = contact.activeConn {
                    m.replaceConnReqView(conn.id, contact.id)
                    m.removeChat(conn.id)
                }
            }
        }
    case let .contactSndReady(user, contact):
        if active(user) && contact.directOrUsed {
            await MainActor.run {
                m.updateContact(contact)
                if let conn = contact.activeConn {
                    m.replaceConnReqView(conn.id, contact.id)
                    m.removeChat(conn.id)
                }
            }
        }
    case let .receivedContactRequest(user, contactRequest, chat_):
        if active(user) {
            await MainActor.run {
                if let chat = chat_ { // means contact request was created with contact, so we need to add/update contact chat
                    if !m.hasChat(chat.id) {
                        m.addChat(Chat(chat))
                    } else if m.chatId == chat.id {
                        m.updateChatInfo(chat.chatInfo)
                    } else {
                        m.replaceChat(chat.id, Chat(chat))
                    }
                } else {
                    let cInfo = ChatInfo.contactRequest(contactRequest: contactRequest)
                    if m.hasChat(contactRequest.id) {
                        m.updateChatInfo(cInfo)
                    } else {
                        m.addChat(Chat(
                            chatInfo: cInfo,
                            chatItems: []
                        ))
                    }
                }
            }
        }
        NtfManager.shared.notifyContactRequest(user, contactRequest)
    case let .contactUpdated(user, toContact):
        if active(user) && m.hasChat(toContact.id) {
            await MainActor.run {
                let cInfo = ChatInfo.direct(contact: toContact)
                m.updateChatInfo(cInfo)
            }
        }
    case let .nameOrderChanged(user, nameOrder):
        await MainActor.run {
            m.updateUser(user)
            NamesModel.shared.update(userId: user.userId, order: nameOrder)
        }
    case let .nameMoved(user, contactIds, groupIds):
        if active(user) {
            await MainActor.run {
                for contactId in contactIds {
                    if case var .direct(contact)? = m.getContactChat(contactId)?.chatInfo {
                        contact.profile.contactDomainVerified = .moved
                        m.updateChatInfo(.direct(contact: contact))
                    }
                }
                for groupId in groupIds {
                    if case var .group(groupInfo, _)? = m.getGroupChat(groupId)?.chatInfo {
                        groupInfo.groupDomainVerified = .moved
                        m.updateChatInfo(.group(groupInfo: groupInfo, groupChatScope: nil))
                    }
                }
            }
        }
    case let .groupMemberUpdated(user, groupInfo, _, toMember):
        if active(user) {
            await MainActor.run {
                _ = m.upsertGroupMember(groupInfo, toMember)
            }
        }
    case let .subscriptionStatus(status, connections):
        if let chatAgentConnId = m.chatAgentConnId, connections.contains(chatAgentConnId) {
            await MainActor.run {
                m.chatSubStatus = status
            }
        }
    case let .chatInfoUpdated(user, chatInfo):
        if active(user) {
            await MainActor.run {
                m.updateChatInfo(chatInfo)
            }
        }
    case let .newChatItems(user, chatItems):
        for chatItem in chatItems {
            let cInfo = chatItem.chatInfo
            let cItem = chatItem.chatItem
            await MainActor.run {
                if active(user) {
                    m.addChatItem(cInfo, cItem)
                    if cItem.isActiveReport {
                        m.increaseGroupReportsCounter(cInfo.id)
                    }
                } else if cItem.isRcvNew && cInfo.ntfsEnabled(chatItem: cItem) {
                    m.increaseUnreadCounter(user: user)
                }
            }
            if let file = cItem.autoReceiveFile() {
                Task {
                    await receiveFile(user: user, fileId: file.fileId, auto: true)
                }
            }
            if cItem.showNotification {
                NtfManager.shared.notifyMessageReceived(user, cInfo, cItem)
            }
        }
    case let .chatItemsStatusesUpdated(user, chatItems):
        for chatItem in chatItems {
            let cInfo = chatItem.chatInfo
            let cItem = chatItem.chatItem
            if !cItem.isDeletedContent && active(user) {
                _ = await MainActor.run { m.upsertChatItem(cInfo, cItem) }
            }
            if let endTask = m.messageDelivery[cItem.id] {
                switch cItem.meta.itemStatus {
                case .sndNew: ()
                case .sndSent: endTask()
                case .sndRcvd: endTask()
                case .sndErrorAuth: endTask()
                case .sndError: endTask()
                case .sndWarning: endTask()
                case .rcvNew: ()
                case .rcvRead: ()
                case .invalid: ()
                }
            }
        }
    case let .chatItemUpdated(user, update):
        await chatItemUpdate(user, update)
    case let .chatItemReaction(user, _, r):
        if active(user) {
            await MainActor.run {
                m.updateChatItem(r.chatInfo, r.chatReaction.chatItem)
            }
        }
    case let .chatItemsDeleted(user, items, _):
        await endFileUploadTasks(items)
        if !active(user) {
            for item in items {
                let d = item.deletedChatItem
                if item.toChatItem == nil && d.chatItem.isRcvNew && d.chatInfo.ntfsEnabled(chatItem: d.chatItem) {
                    await MainActor.run {
                        m.decreaseUnreadCounter(user: user)
                    }
                }
            }
            return
        }

        await MainActor.run {
            for item in items {
                if let toChatItem = item.toChatItem {
                    _ = m.upsertChatItem(toChatItem.chatInfo, toChatItem.chatItem)
                } else {
                    m.removeChatItem(item.deletedChatItem.chatInfo, item.deletedChatItem.chatItem)
                }
                if item.deletedChatItem.chatItem.isActiveReport {
                    m.decreaseGroupReportsCounter(item.deletedChatItem.chatInfo.id)
                }
            }
            if let updatedChatInfo = items.last?.deletedChatItem.chatInfo {
                m.updateChatInfo(updatedChatInfo)
            }
        }
    case let .groupChatItemsDeleted(user, groupInfo, chatItemIDs, _, member_):
        await groupChatItemsDeleted(user, groupInfo, chatItemIDs, member_)
    case let .receivedGroupInvitation(user, groupInfo, _, _),
         let .receivedGroupInvitationViaGroup(user, groupInfo, _, _, _):
        if active(user) {
            await MainActor.run {
                m.updateGroup(groupInfo) // update so that repeat group invitations are not duplicated
                // NtfManager.shared.notifyContactRequest(contactRequest) // TODO notifyGroupInvitation?
            }
        }
    case let .userAcceptedGroupSent(user, groupInfo, hostContact):
        if !active(user) { return }

        await MainActor.run {
            m.updateGroup(groupInfo)
            if let conn = hostContact?.activeConn {
                m.replaceConnReqView(conn.id, groupInfo.id)
                m.removeChat(conn.id)
            }
        }
    case let .groupLinkConnecting(user, groupInfo, hostMember):
        if !active(user) { return }
        await MainActor.run {
            m.updateGroup(groupInfo)
            _ = m.upsertGroupMember(groupInfo, hostMember)
            if let hostConn = hostMember.activeConn {
                m.replaceConnReqView(hostConn.id, groupInfo.id)
                m.removeChat(hostConn.id)
            }
        }
    case let .businessLinkConnecting(user, groupInfo, _, fromContact):
        if !active(user) { return }

        await MainActor.run {
            m.updateGroup(groupInfo)
        }
        if m.chatId == fromContact.id {
            ItemsModel.shared.loadOpenChat(groupInfo.id)
        }
        await MainActor.run {
            m.removeChat(fromContact.id)
        }
    case let .joinedGroupMemberConnecting(user, groupInfo, _, member):
        if active(user) {
            await MainActor.run {
                _ = m.upsertGroupMember(groupInfo, member)
            }
        }
    case let .memberAcceptedByOther(user, groupInfo, _, member):
        if active(user) {
            await MainActor.run {
                _ = m.upsertGroupMember(groupInfo, member)
                m.updateGroup(groupInfo)
            }
        }
    case let .deletedMemberUser(user, groupInfo, member, withMessages): // TODO update user member
        if active(user) {
            await MainActor.run {
                m.updateGroup(groupInfo)
                if withMessages {
                    m.removeMemberItems(groupInfo.membership, byMember: member, groupInfo)
                }
            }
        }
    case let .deletedMember(user, groupInfo, byMember, deletedMember, withMessages):
        if active(user) {
            await MainActor.run {
                m.updateGroup(groupInfo)
                _ = m.upsertGroupMember(groupInfo, deletedMember)
                if withMessages {
                    m.removeMemberItems(deletedMember, byMember: byMember, groupInfo)
                }
            }
        }
    case let .leftMember(user, groupInfo, member):
        if active(user) {
            await MainActor.run {
                m.updateGroup(groupInfo)
                _ = m.upsertGroupMember(groupInfo, member)
            }
        }
    case let .groupDeleted(user, groupInfo, _): // TODO update user member
        if active(user) {
            await MainActor.run {
                m.updateGroup(groupInfo)
            }
        }
    case let .userJoinedGroup(user, groupInfo, hostMember):
        if active(user) {
            await MainActor.run {
                m.updateGroup(groupInfo)
                _ = m.upsertGroupMember(groupInfo, hostMember)
            }
            if m.chatId == groupInfo.id {
                if groupInfo.membership.memberPending {
                    await MainActor.run {
                        m.secondaryPendingInviteeChatOpened = true
                    }
                } else if case .memberSupport(nil) = m.secondaryIM?.groupScopeInfo {
                    await MainActor.run {
                        m.secondaryPendingInviteeChatOpened = false
                    }
                }
            }
        }
    case let .joinedGroupMember(user, groupInfo, member):
        if active(user) {
            await MainActor.run {
                _ = m.upsertGroupMember(groupInfo, member)
            }
        }
    case let .connectedToGroupMember(user, groupInfo, member, memberContact):
        if active(user) {
            await MainActor.run {
                _ = m.upsertGroupMember(groupInfo, member)
            }
        }
    case let .groupUpdated(user, toGroup):
        if active(user) {
            await MainActor.run {
                m.updateGroup(toGroup)
            }
        }
    case let .groupLinkDataUpdated(user, groupInfo, _, groupRelays, _):
        if active(user) {
            await MainActor.run {
                m.updateGroup(groupInfo)
                let relaysModel = ChannelRelaysModel.shared
                if relaysModel.groupId == groupInfo.groupId {
                    relaysModel.set(groupId: groupInfo.groupId, groupRelays: groupRelays)
                }
            }
        }
    case let .groupRelayUpdated(user, groupInfo, member, groupRelay):
        if active(user) {
            await MainActor.run {
                _ = m.upsertGroupMember(groupInfo, member)
                ChannelRelaysModel.shared.updateRelay(groupInfo, groupRelay)
            }
        }
    case let .memberRole(user, groupInfo, byMember: _, member: member, fromRole: _, toRole: _):
        if active(user) {
            await MainActor.run {
                m.updateGroup(groupInfo)
                _ = m.upsertGroupMember(groupInfo, member)
            }
        }
    case let .memberBlockedForAll(user, groupInfo, byMember: _, member: member, blocked: _):
        if active(user) {
            await MainActor.run {
                m.updateGroup(groupInfo)
                _ = m.upsertGroupMember(groupInfo, member)
            }
        }
    case let .newMemberContactReceivedInv(user, contact, _, _):
        if active(user) {
            await MainActor.run {
                m.updateContact(contact)
            }
        }
    case let .rcvFileAccepted(user, aChatItem): // usually rcvFileAccepted is a response, but it's also an event for XFTP files auto-accepted from NSE
        await chatItemSimpleUpdate(user, aChatItem)
// TODO when aChatItem added
//    case let .rcvFileAcceptedSndCancelled(user, aChatItem, _): // usually rcvFileAcceptedSndCancelled is a response, but it's also an event for legacy files auto-accepted from NSE.
//        await chatItemSimpleUpdate(user, aChatItem)
//        Task { cleanupFile(aChatItem) }
    case let .rcvFileStart(user, aChatItem):
        await chatItemSimpleUpdate(user, aChatItem)
    case let .rcvFileComplete(user, aChatItem):
        await chatItemSimpleUpdate(user, aChatItem)
        if active(user), let file = aChatItem.chatItem.file, m.receivedFileToOpen(file) {
            await MainActor.run { m.openReceivedFile(file) }
        }
    case let .rcvFileSndCancelled(user, aChatItem, _):
        await chatItemSimpleUpdate(user, aChatItem)
        Task { cleanupFile(aChatItem) }
    case let .rcvFileProgressXFTP(user, aChatItem, _, _, _):
        if let aChatItem = aChatItem {
            await chatItemSimpleUpdate(user, aChatItem)
        }
    case let .rcvFileError(user, aChatItem, _, _):
        if let aChatItem = aChatItem {
            await chatItemSimpleUpdate(user, aChatItem)
            Task { cleanupFile(aChatItem) }
        }
    case let .rcvFileWarning(user, aChatItem, _, _):
        if let aChatItem = aChatItem {
            await chatItemSimpleUpdate(user, aChatItem)
        }
    case let .sndFileStart(user, aChatItem, _):
        await chatItemSimpleUpdate(user, aChatItem)
    case let .sndFileComplete(user, aChatItem, _):
        await chatItemSimpleUpdate(user, aChatItem)
        Task { cleanupDirectFile(aChatItem) }
    case let .sndFileRcvCancelled(user, aChatItem, _):
        if let aChatItem = aChatItem {
            await chatItemSimpleUpdate(user, aChatItem)
            Task { cleanupDirectFile(aChatItem) }
        }
    case let .sndFileProgressXFTP(user, aChatItem, _, _, _):
        if let aChatItem = aChatItem {
            await chatItemSimpleUpdate(user, aChatItem)
        }
    case let .sndFileCompleteXFTP(user, aChatItem, fileTransferMeta):
        await chatItemSimpleUpdate(user, aChatItem)
        await endFileUploadTask(fileTransferMeta.fileId)
    case let .sndFileError(user, aChatItem, fileTransferMeta, _):
        if let aChatItem = aChatItem {
            await chatItemSimpleUpdate(user, aChatItem)
            Task { cleanupFile(aChatItem) }
        }
        await endFileUploadTask(fileTransferMeta.fileId)
    case let .sndFileWarning(user, aChatItem, _, _):
        if let aChatItem = aChatItem {
            await chatItemSimpleUpdate(user, aChatItem)
        }
    case let .callInvitation(invitation):
        await MainActor.run {
            m.callInvitations[invitation.contact.id] = invitation
        }
        activateCall(invitation)
    case let .callOffer(_, contact, callType, offer, sharedKey, askConfirmation):
        await withCall(contact) { call in
            await MainActor.run {
                call.callState = .offerReceived
                call.sharedKey = sharedKey
            }
            if askConfirmation {
                showUnencryptedCallAlert(call) {
                    Task { await processCallOffer(callType, offer, sharedKey) }
                }
            } else {
                await processCallOffer(callType, offer, sharedKey)
            }
        }
    case let .callAnswer(_, contact, answer):
        await withCall(contact) { call in
            await MainActor.run {
                call.callState = .answerReceived
            }
            await m.callCommand.processCommand(.answer(answer: answer.rtcSession, iceCandidates: answer.rtcIceCandidates))
        }
    case let .callExtraInfo(_, contact, extraInfo):
        await withCall(contact) { _ in
            await m.callCommand.processCommand(.ice(iceCandidates: extraInfo.rtcIceCandidates, session: extraInfo.rtcSession))
        }
    case let .callEnded(_, contact):
        if let invitation = await MainActor.run(body: { m.callInvitations.removeValue(forKey: contact.id) }) {
            CallController.shared.reportCallRemoteEnded(invitation: invitation)
        }
        await withCall(contact) { call in
            await m.callCommand.processCommand(.end)
            CallController.shared.reportCallRemoteEnded(call: call)
        }
    case .chatSuspended:
        chatSuspended()
    case let .contactSwitch(user, contact, switchProgress):
        if active(user) {
            await MainActor.run {
                m.updateContactConnectionStats(contact, switchProgress.connectionStats)
            }
        }
    case let .groupMemberSwitch(user, groupInfo, member, switchProgress):
        if active(user) {
            await MainActor.run {
                m.updateGroupMemberConnectionStats(groupInfo, member, switchProgress.connectionStats)
            }
        }
    case let .contactRatchetSync(user, contact, ratchetSyncProgress):
        if active(user) {
            await MainActor.run {
                m.updateContactConnectionStats(contact, ratchetSyncProgress.connectionStats)
            }
        }
    case let .groupMemberRatchetSync(user, groupInfo, member, ratchetSyncProgress):
        if active(user) {
            await MainActor.run {
                m.updateGroupMemberConnectionStats(groupInfo, member, ratchetSyncProgress.connectionStats)
            }
        }
    case let .contactDisabled(user, contact):
        if active(user) {
            await MainActor.run {
                m.updateContact(contact)
            }
        }
    case let .remoteCtrlFound(remoteCtrl, ctrlAppInfo_, appVersion, compatible):
        await MainActor.run {
            if let sess = m.remoteCtrlSession, case .searching = sess.sessionState {
                let state = UIRemoteCtrlSessionState.found(remoteCtrl: remoteCtrl, compatible: compatible)
                m.remoteCtrlSession = RemoteCtrlSession(
                    ctrlAppInfo: ctrlAppInfo_,
                    appVersion: appVersion,
                    sessionState: state
                )
            }
        }
    case let .remoteCtrlSessionCode(remoteCtrl_, sessionCode):
        await MainActor.run {
            let state = UIRemoteCtrlSessionState.pendingConfirmation(remoteCtrl_: remoteCtrl_, sessionCode: sessionCode)
            m.remoteCtrlSession = m.remoteCtrlSession?.updateState(state)
        }
    case let .remoteCtrlConnected(remoteCtrl):
        // TODO currently it is returned in response to command, so it is redundant
        await MainActor.run {
            let state = UIRemoteCtrlSessionState.connected(remoteCtrl: remoteCtrl, sessionCode: m.remoteCtrlSession?.sessionCode ?? "")
            m.remoteCtrlSession = m.remoteCtrlSession?.updateState(state)
        }
    case let .remoteCtrlStopped(_, rcStopReason):
        // This delay is needed to cancel the session that fails on network failure,
        // e.g. when user did not grant permission to access local network yet.
        if let sess = m.remoteCtrlSession {
            await MainActor.run {
                m.remoteCtrlSession = nil
                dismissAllSheets() {
                    switch rcStopReason {
                    case .disconnected:
                        ()
                    case .connectionFailed(.errorAgent(.RCP(.identity))):
                        AlertManager.shared.showAlertMsg(
                            title: "Connection with desktop stopped",
                            message: "This link was used with another mobile device, please create a new link on the desktop."
                        )
                    default:
                        AlertManager.shared.showAlert(Alert(
                            title: Text("Connection with desktop stopped"),
                            message: Text("Please check that mobile and desktop are connected to the same local network, and that desktop firewall allows the connection.\nPlease share any other issues with the developers."),
                            primaryButton: .default(Text("Ok")),
                            secondaryButton: .default(Text("Copy error")) { UIPasteboard.general.string = String(describing: rcStopReason) }
                        ))
                    }
                }
            }
            if case .connected = sess.sessionState {
                DispatchQueue.main.asyncAfter(deadline: .now() + 0.1) {
                    switchToLocalSession()
                }
            }
        }
    case let .contactPQEnabled(user, contact, _):
        if active(user) {
            await MainActor.run {
                m.updateContact(contact)
            }
        }
    case let .badgeChanged(user, badgeState):
        await MainActor.run {
            // read by core after retiring or presenting, so it carries the profile badge as changed
            m.updateUser(user)
            if active(user) {
                BadgeModel.shared.set(userId: user.userId, badgeState: badgeState)
            }
        }
    case let .badgeAlert(user, badgeAlert):
        if active(user) {
            await MainActor.run {
                BadgeModel.shared.setAlert(userId: user.userId, alert: badgeAlert)
            }
        }
    case let .storePurchaseCredited(user, invoiceId):
        Task { await BadgeStore.shared.storePurchaseCredited(user, invoiceId) }
    case let .storePurchaseRefused(user, invoiceId, refusal):
        Task { await BadgeStore.shared.storePurchaseRefused(user, invoiceId, refusal) }
    default:
        logger.debug("unsupported event: \(res.responseType)")
    }

    func withCall(_ contact: Contact, _ perform: (Call) async -> Void) async {
        if let call = m.activeCall, call.contact.apiId == contact.apiId {
            await perform(call)
        } else {
            logger.debug("processReceivedMsg: ignoring \(res.responseType), not in call with the contact \(contact.id)")
        }
    }

    func processCallOffer(_ callType: CallType, _ offer: WebRTCSession, _ sharedKey: String?) async {
        let useRelay = UserDefaults.standard.bool(forKey: DEFAULT_WEBRTC_POLICY_RELAY)
        let iceServers = getIceServers()
        logger.debug(".callOffer useRelay \(useRelay)")
        logger.debug(".callOffer iceServers \(String(describing: iceServers))")
        await m.callCommand.processCommand(.offer(
            offer: offer.rtcSession,
            iceCandidates: offer.rtcIceCandidates,
            media: callType.media, aesKey: sharedKey,
            iceServers: iceServers,
            relay: useRelay
        ))
    }

    func showUnencryptedCallAlert(_ call: Call, onContinue: @escaping () -> Void) {
        DispatchQueue.main.async {
            showAlert(
                NSLocalizedString("Call is not encrypted", comment: "alert title"),
                message: String.localizedStringWithFormat(NSLocalizedString("%@ accepted the call without end-to-end encryption.", comment: "alert message"), call.contact.displayName),
                actions: {[
                    UIAlertAction(title: NSLocalizedString("End call", comment: "alert action"), style: .destructive) { _ in
                        // the call may have ended, or a new one started with the same contact, while the alert was shown
                        guard m.activeCall === call else { return }
                        if let uuid = call.callUUID {
                            CallController.shared.endCall(callUUID: uuid)
                        } else {
                            CallController.shared.endCall(call: call) {}
                        }
                    },
                    UIAlertAction(title: NSLocalizedString("Continue", comment: "alert action"), style: .default) { _ in
                        if m.activeCall === call { onContinue() }
                    }
                ]}
            )
        }
    }
}

func switchToLocalSession() {
    let m = ChatModel.shared
    m.remoteCtrlSession = nil
    do {
        m.users = try listUsers()
        try getUserChatData()
    } catch let error {
        logger.debug("error updating chat data: \(responseError(error))")
    }
}

func active(_ user: any UserLike) -> Bool {
    user.userId == ChatModel.shared.currentUser?.id
}

func chatItemSimpleUpdate(_ user: any UserLike, _ aChatItem: AChatItem) async {
    let m = ChatModel.shared
    let cInfo = aChatItem.chatInfo
    let cItem = aChatItem.chatItem
    if active(user) {
        if await MainActor.run(body: { m.upsertChatItem(cInfo, cItem) }) {
            if cItem.showNotification {
                NtfManager.shared.notifyMessageReceived(user, cInfo, cItem)
            }
        }
    }
}

func chatItemUpdate(_ user: any UserLike, _ update: AChatItemUpdate) async {
    let m = ChatModel.shared
    let cInfo = update.chatInfo
    let cItem = update.chatItem
    let prevItem = update.prevChatItem
    if active(user) {
        if await MainActor.run(body: { m.applyChatItemUpdate(cInfo, cItem, prevItem) }) {
            if cItem.showNotification {
                NtfManager.shared.notifyMessageReceived(user, cInfo, cItem)
            }
        }
    } else {
        let change = unreadCountChange(prevItem, cItem) { $0.isRcvNew && cInfo.ntfsEnabled(chatItem: $0) }
        if change > 0 {
            await MainActor.run { m.increaseUnreadCounter(user: user) }
        } else if change < 0 {
            await MainActor.run { m.decreaseUnreadCounter(user: user) }
        }
    }
}

func groupChatItemsDeleted(_ user: UserRef, _ groupInfo: GroupInfo, _ chatItemIDs: Set<Int64>, _ member_: GroupMember?) async {
    let m = ChatModel.shared
    if !active(user) {
        do {
            let users = try listUsers()
            await MainActor.run {
                m.users = users
            }
        } catch {
            logger.error("Error loading users: \(error)")
        }
        return
    }
    let im = ItemsModel.shared
    let cInfo = ChatInfo.group(groupInfo: groupInfo, groupChatScope: nil)
    await MainActor.run {
        m.decreaseGroupReportsCounter(cInfo.id, by: chatItemIDs.count)
    }
    var notFound = chatItemIDs.count
    for ci in im.reversedChatItems {
        if chatItemIDs.contains(ci.id) {
            let deleted = if case let .groupRcv(groupMember) = ci.chatDir, let member_, groupMember.groupMemberId != member_.groupMemberId {
                CIDeleted.moderated(deletedTs: Date.now, byGroupMember: member_)
            } else {
                CIDeleted.deleted(deletedTs: Date.now)
            }
            await MainActor.run {
                var newItem = ci
                newItem.meta.itemDeleted = deleted
                _ = m.upsertChatItem(cInfo, newItem)
            }
            notFound -= 1
            if notFound == 0 { break }
        }
    }
}

func refreshCallInvitations() async throws {
    let m = ChatModel.shared
    let callInvitations = try await apiGetCallInvitations()
    await MainActor.run {
        m.callInvitations = callsByChat(callInvitations)
        if let (chatId, ntfAction) = m.ntfCallInvitationAction,
           let invitation = m.callInvitations.removeValue(forKey: chatId) {
            m.ntfCallInvitationAction = nil
            CallController.shared.callAction(invitation: invitation, action: ntfAction)
        } else if let invitation = callInvitations.last(where: { $0.user.showNotifications }) {
            activateCall(invitation)
        }
    }
}

func justRefreshCallInvitations() async throws {
    let callInvitations = try apiGetCallInvitationsSync()
    await MainActor.run {
        ChatModel.shared.callInvitations = callsByChat(callInvitations)
    }
}

private func callsByChat(_ callInvitations: [RcvCallInvitation]) -> [ChatId: RcvCallInvitation] {
    callInvitations.reduce(into: [ChatId: RcvCallInvitation]()) {
        result, inv in result[inv.contact.id] = inv
    }
}

func activateCall(_ callInvitation: RcvCallInvitation) {
    let m = ChatModel.shared
    logger.debug("reportNewIncomingCall activeCallUUID \(String(describing: m.activeCall?.callUUID)) invitationUUID \(String(describing: callInvitation.callUUID))")
    if !callInvitation.user.showNotifications || m.activeCall?.callUUID == callInvitation.callUUID { return }
    CallController.shared.reportNewIncomingCall(invitation: callInvitation) { error in
        if let error = error {
            DispatchQueue.main.async {
                m.callInvitations[callInvitation.contact.id]?.callUUID = nil
            }
            logger.error("reportNewIncomingCall error: \(error.localizedDescription)")
        } else {
            logger.debug("reportNewIncomingCall success")
        }
    }
}

private struct UserResponse: Decodable {
    var user: User?
    var error: String?
}

private func showClientNotice(_ server: String, _ preset: Bool, _ expiresAt: Date?) {
    DispatchQueue.main.async {
        var message = "Server: \(server).\nConditions of use violation notice received from \(preset ? "preset" : "this") server.\nNo IDs shared, see How it works."
        if let expiresAt {
            message += "\n\nNew addresses can be created after \(expiresAt.formatted(date: .abbreviated, time: .shortened))."
        }
        showAlert("Not allowed", message: message) {
            let howItWorks = UIAlertAction(title: NSLocalizedString("How it works", comment: "alert button"), style: .default, handler: { _ in
                UIApplication.shared.open(contentModerationPostLink)
            })
            return preset
                    ? [
                        okAlertAction,
                        UIAlertAction(title: NSLocalizedString("Conditions of use", comment: "alert button"), style: .default, handler: { _ in
                            UIApplication.shared.open(conditionsURL)
                        }),
                        howItWorks
                    ]
                    : [okAlertAction, howItWorks]
        }
    }
}
