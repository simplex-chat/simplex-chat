//
//  CIVoiceView.swift
//  SimpleX (iOS)
//
//  Created by JRoberts on 22.11.2022.
//  Copyright © 2022 SimpleX Chat. All rights reserved.
//
// Spec: spec/client/chat-view.md

import SwiftUI
import SimpleXChat

// Spec: spec/client/chat-view.md#CIVoiceView
struct CIVoiceView: View {
    @ObservedObject var chat: Chat
    @EnvironmentObject var theme: AppTheme
    @Environment(\.chatLayout) private var chatLayout
    @Environment(\.showTimestamp) private var showTimestamp
    var chatItem: ChatItem
    let recordingFile: CIFile?
    let duration: Int
    @State var audioPlayer: AudioPlayer? = nil
    @State var playbackState: VoiceMessagePlaybackState = .noPlayback
    @State var playbackTime: TimeInterval? = nil
    @State var playbackSpeed: PlaybackSpeed = .x1

    @Binding var allowMenu: Bool
    var smallViewSize: CGFloat?
    @State private var seek: (TimeInterval) -> Void = { _ in }

    var body: some View {
        Group {
            if smallViewSize != nil {
                HStack(spacing: 10) {
                    player()
                    playerTime()
                        .allowsHitTesting(false)
                    if showsSlider {
                        playbackSlider()
                    }
                }
            } else if chatItem.chatDir.sent && chatLayout != .terminal {
                VStack (alignment: .trailing, spacing: 6) {
                    HStack {
                        if showsSlider {
                            playbackSlider()
                        }
                        playerTime()
                        player()
                    }
                    .frame(alignment: .trailing)
                    HStack(alignment: .firstTextBaseline, spacing: 7) {
                        if playbackInProgress {
                            speedButton(.trailing, reserve: AllPlaybackSpeeds())
                        }
                        metaView()
                    }
                    .padding(.trailing, 10)
                }
            } else {
                ItemWithMeta {
                    if chatLayout == .terminal {
                        TerminalVoiceMeta(chat: chat, chatItem: chatItem, speed: $playbackSpeed, inProgress: playbackInProgress)
                    } else {
                        metaView()
                    }
                } content: { inlineMeta in
                    VStack (alignment: .leading, spacing: 6) {
                        if #available(iOS 16, *) {
                            VoiceControlsLayout(hasSlider: showsSlider, keepsSliderLine: chatLayout == .terminal, hasMetaGrowth: metaGrows) {
                                controls()
                                if metaGrows {
                                    SpeedBeforeMeta(speed: $playbackSpeed).hidden()
                                }
                            }
                        } else {
                            HStack {
                                controls()
                            }
                            .frame(alignment: .leading)
                        }
                        if let inlineMeta {
                            HStack(alignment: .firstTextBaseline, spacing: 8) {
                                inlineMeta
                                if playbackInProgress {
                                    speedButton(.leading, reserve: AllPlaybackSpeeds())
                                }
                            }
                            .padding(.leading, -6)
                        }
                    }
                }
            }
        }
        .padding(.top, chatLayout == .terminal ? 0 : 4)
        .padding(.bottom, chatLayout == .terminal ? terminalCardBottomGap(chatItem) : 8)
        .padding(.leading, chatLayout == .terminal ? chatItemTextPadding : 0)
    }

    private var playbackInProgress: Bool {
        playbackState.inProgress(at: playbackTime)
    }

    private var showsSlider: Bool {
        playbackInProgress || !allowMenu
    }

    private var metaGrows: Bool {
        chatLayout == .terminal && !showTimestamp && !playbackInProgress
    }

    @ViewBuilder private func controls() -> some View {
        player()
        playerTime()
        if showsSlider {
            playbackSlider()
        }
    }

    private func speedButton(_ alignment: Alignment, reserve: some View) -> some View {
        PlaybackSpeedButton(speed: $playbackSpeed, alignment: alignment, reserve: reserve)
    }

    private func player() -> some View {
        let sizeMultiplier: CGFloat = if let sz = smallViewSize {
            voiceMessageSizeBasedOnSquareSize(sz) / 56
        } else {
            1
        }
        return VoiceMessagePlayer(
            chat: chat,
            chatItem: chatItem,
            recordingFile: recordingFile,
            recordingTime: TimeInterval(duration),
            showBackground: true,
            seek: $seek,
            audioPlayer: $audioPlayer,
            playbackState: $playbackState,
            playbackTime: $playbackTime,
            playbackSpeed: $playbackSpeed,
            allowMenu: $allowMenu,
            sizeMultiplier: sizeMultiplier
        )
    }

    private func playerTime() -> some View {
        VoiceMessagePlayerTime(
            recordingTime: TimeInterval(duration),
            playbackState: $playbackState,
            playbackTime: $playbackTime
        )
        .fixedSize()
        .foregroundColor(theme.colors.secondary)
    }
    
    private func playbackSlider() -> some View {
            ComposeVoiceView.SliderBar(
                length: TimeInterval(duration),
                progress: $playbackTime,
                seek: {
                    let time = max(0.0001, $0)
                    seek(time)
                    playbackTime = time
                })
            .onChange(of: .playing == playbackState || (playbackTime ?? 0) > 0) { show in
                if !show {
                    allowMenu = true
                }
            }
            .tint(theme.colors.primary)
    }

    private func metaView() -> some View {
        CIMetaView(chat: chat, chatItem: chatItem, metaColor: theme.colors.secondary)
    }
}

@available(iOS 16, *)
private struct VoiceControlsLayout: Layout {
    private static let sliderMinWidth: CGFloat = 44
    private static let sliderGap: CGFloat = 8
    private static let sliderLineHeight: CGFloat = 44
    var hasSlider: Bool
    var keepsSliderLine: Bool
    var hasMetaGrowth: Bool

    func sizeThatFits(proposal: ProposedViewSize, subviews: Subviews, cache: inout ()) -> CGSize {
        placement(proposal.width, subviews).size
    }

    func placeSubviews(in bounds: CGRect, proposal: ProposedViewSize, subviews: Subviews, cache: inout ()) {
        for (subview, frame) in zip(subviews, placement(bounds.width, subviews).frames) {
            subview.place(at: CGPoint(x: bounds.minX + frame.minX, y: bounds.minY + frame.minY), proposal: ProposedViewSize(frame.size))
        }
    }

    func explicitAlignment(of guide: VerticalAlignment, in bounds: CGRect, proposal: ProposedViewSize, subviews: Subviews, cache: inout ()) -> CGFloat? {
        let p = placement(bounds.width, subviews)
        let values = zip(subviews, p.frames.prefix(p.lineCount)).compactMap { subview, frame in
            subview.dimensions(in: ProposedViewSize(frame.size))[explicit: guide].map { bounds.minY + frame.minY + $0 }
        }
        return guide == .firstTextBaseline ? values.min() : values.max()
    }

    private func placement(_ width: CGFloat?, _ subviews: Subviews) -> (size: CGSize, frames: [CGRect], lineCount: Int) {
        let views = hasMetaGrowth ? subviews.dropLast() : subviews
        let metaGrowth = hasMetaGrowth ? subviews.last?.sizeThatFits(.unspecified).width ?? 0 : 0
        let growthFrame: [CGRect] = hasMetaGrowth ? [.zero] : []
        var line: [CGRect] = []
        for (i, subview) in views.enumerated().prefix(hasSlider ? views.count - 1 : views.count) {
            let x = line.last.map { $0.maxX + views[i - 1].spacing.distance(to: subview.spacing, along: .horizontal) } ?? 0
            line.append(CGRect(origin: CGPoint(x: x, y: 0), size: subview.sizeThatFits(.unspecified)))
        }
        let sliderX = (line.last?.maxX ?? 0) + Self.sliderGap
        let sliderBeside = width.map { $0 - metaGrowth - sliderX >= Self.sliderMinWidth } ?? true
        if hasSlider, sliderBeside, let slider = views.last {
            line.append(CGRect(origin: CGPoint(x: sliderX, y: 0), size: slider.sizeThatFits(ProposedViewSize(width: width.map { $0 - sliderX }, height: nil))))
        }
        let lineWidth = line.last?.maxX ?? 0
        let lineHeight = line.map(\.height).max() ?? 0
        let centered = line.map { $0.offsetBy(dx: 0, dy: (lineHeight - $0.height) / 2) }
        if sliderBeside || !(hasSlider || keepsSliderLine) {
            return (CGSize(width: lineWidth, height: lineHeight), centered + growthFrame, centered.count)
        }
        let below = hasSlider ? views.last.map { CGRect(origin: .zero, size: $0.sizeThatFits(ProposedViewSize(width: width, height: nil))) } : nil
        return (
            CGSize(width: max(lineWidth, below?.width ?? 0), height: lineHeight + Self.sliderLineHeight),
            centered + (below.map { [$0.offsetBy(dx: 0, dy: lineHeight + (Self.sliderLineHeight - $0.height) / 2)] } ?? []) + growthFrame,
            centered.count
        )
    }
}

struct VoiceMessagePlayerTime: View {
    var recordingTime: TimeInterval
    @Binding var playbackState: VoiceMessagePlaybackState
    @Binding var playbackTime: TimeInterval?

    var body: some View {
        ZStack(alignment: .leading) {
            Text(String("66:66")).foregroundColor(.clear)
            switch playbackState {
            case .noPlayback:
                Text(voiceMessageTime(recordingTime))
            case .playing:
                Text(voiceMessageTime_(playbackTime))
            case .paused:
                Text(voiceMessageTime_(playbackTime))
            }
        }
    }
}

struct AllPlaybackSpeeds: View {
    var body: some View {
        ZStack {
            ForEach(PlaybackSpeed.allCases, id: \.self) { Text($0.text) }
        }
    }
}

struct PlaybackSpeedButton<Reserve: View>: View {
    @EnvironmentObject var theme: AppTheme
    @Binding var speed: PlaybackSpeed
    var alignment: Alignment
    var reserve: Reserve

    var body: some View {
        Menu {
            speedPicker(PlaybackSpeed.main)
            Menu("More…") {
                speedPicker(PlaybackSpeed.allCases)
            }
        } label: {
            reserve
                .hidden()
                .fixedSize()
                .modifier(SpeedTapArea())
                .overlay(alignment: alignment) {
                    Text(speed.text)
                        .foregroundColor(theme.colors.primary)
                        .fixedSize()
                        .modifier(SpeedTapArea())
                }
                .font(.caption)
        } primaryAction: {
            speed = speed.next
        }
        .accessibilityLabel("Playback speed")
        .accessibilityValue(speed.text)
    }

    private func speedPicker(_ speeds: [PlaybackSpeed]) -> some View {
        Picker(String(), selection: $speed) {
            ForEach(speeds, id: \.self) { Text($0.text).tag($0) }
        }
    }
}

private struct SpeedTapArea: ViewModifier {
    func body(content: Content) -> some View {
        content
            .padding(.vertical, 14)
            .contentShape(Rectangle())
            .padding(.vertical, -14)
    }
}

struct SpeedBeforeMeta: View {
    @Binding var speed: PlaybackSpeed

    var body: some View {
        HStack(alignment: .firstTextBaseline, spacing: 0) {
            PlaybackSpeedButton(speed: $speed, alignment: .trailing, reserve: AllPlaybackSpeeds())
            textSpace.font(.caption)
        }
    }
}

struct TerminalVoiceMeta: View {
    @EnvironmentObject var theme: AppTheme
    @Environment(\.showTimestamp) private var showTimestamp
    @ObservedObject var chat: Chat
    var chatItem: ChatItem
    @Binding var speed: PlaybackSpeed
    var inProgress: Bool
    var keepsWidth = false

    var body: some View {
        if inProgress && showTimestamp {
            HStack(alignment: .firstTextBaseline, spacing: 0) {
                metaView(timestampReplaced: true)
                textSpace.font(.caption)
                PlaybackSpeedButton(speed: $speed, alignment: .leading, reserve: chatItem.meta.timestampText)
            }
        } else if !showTimestamp && (inProgress || keepsWidth) {
            HStack(alignment: .firstTextBaseline, spacing: 0) {
                if inProgress {
                    SpeedBeforeMeta(speed: $speed)
                } else {
                    SpeedBeforeMeta(speed: $speed).hidden()
                }
                metaView()
            }
            .fixedSize()
        } else {
            metaView()
        }
    }

    private func metaView(timestampReplaced: Bool = false) -> some View {
        CIMetaView(chat: chat, chatItem: chatItem, metaColor: theme.colors.secondary, timestampReplaced: timestampReplaced)
    }
}

struct VoiceMessagePlayer: View {
    @ObservedObject var chat: Chat
    @EnvironmentObject var chatModel: ChatModel
    @EnvironmentObject var theme: AppTheme
    @Environment(\.chatLayout) private var chatLayout
    var chatItem: ChatItem
    var recordingFile: CIFile?
    var recordingTime: TimeInterval
    var showBackground: Bool

    @Binding var seek: (TimeInterval) -> Void
    @Binding var audioPlayer: AudioPlayer?
    @Binding var playbackState: VoiceMessagePlaybackState
    @Binding var playbackTime: TimeInterval?
    @Binding var playbackSpeed: PlaybackSpeed

    @Binding var allowMenu: Bool
    var sizeMultiplier: CGFloat

    var body: some View {
        ZStack {
            if let recordingFile = recordingFile {
                switch recordingFile.fileStatus {
                case .sndStored:
                    if recordingFile.fileProtocol == .local {
                        playbackButton()
                    } else {
                        loadingIcon()
                    }
                case .sndTransfer: loadingIcon()
                case .sndComplete: playbackButton()
                case .sndCancelled: playbackButton()
                case let .sndError(sndFileError):
                    fileStatusIcon("multiply", 14)
                        .simultaneousGesture(TapGesture().onEnded {
                            showFileErrorAlert(sndFileError)
                        })
                case let .sndWarning(sndFileError):
                    fileStatusIcon("exclamationmark.triangle.fill", 16)
                        .simultaneousGesture(TapGesture().onEnded {
                            showFileErrorAlert(sndFileError, temporary: true)
                        })
                case .rcvInvitation: downloadButton(recordingFile, recordingFile.expired ? "multiply" : "play.fill")
                case .rcvAccepted: loadingIcon()
                case .rcvTransfer: loadingIcon()
                case .rcvAborted: downloadButton(recordingFile, "exclamationmark.arrow.circlepath")
                case .rcvComplete: playbackButton()
                case .rcvCancelled: playPauseIcon("play.fill", Color(uiColor: .tertiaryLabel))
                case let .rcvError(rcvFileError):
                    fileStatusIcon("multiply", 14)
                        .simultaneousGesture(TapGesture().onEnded {
                            showFileErrorAlert(rcvFileError, recordingFile)
                        })
                case let .rcvWarning(rcvFileError):
                    fileStatusIcon("exclamationmark.triangle.fill", 16)
                        .simultaneousGesture(TapGesture().onEnded {
                            showFileErrorAlert(rcvFileError, temporary: true)
                        })
                case .invalid: playPauseIcon("play.fill", Color(uiColor: .tertiaryLabel))
                }
            } else {
                playPauseIcon("play.fill", Color(uiColor: .tertiaryLabel))
            }
        }
        .onAppear {
            if audioPlayer == nil {
                let small = sizeMultiplier != 1
                audioPlayer = small ? VoiceItemState.smallView[VoiceItemState.id(chat, chatItem)]?.audioPlayer : VoiceItemState.chatView[VoiceItemState.id(chat, chatItem)]?.audioPlayer
                playbackState = (small ? VoiceItemState.smallView[VoiceItemState.id(chat, chatItem)]?.playbackState : VoiceItemState.chatView[VoiceItemState.id(chat, chatItem)]?.playbackState) ?? .noPlayback
                playbackTime = small ? VoiceItemState.smallView[VoiceItemState.id(chat, chatItem)]?.playbackTime : VoiceItemState.chatView[VoiceItemState.id(chat, chatItem)]?.playbackTime
                playbackSpeed = (small ? VoiceItemState.smallView[VoiceItemState.id(chat, chatItem)]?.playbackSpeed : VoiceItemState.chatView[VoiceItemState.id(chat, chatItem)]?.playbackSpeed) ?? .x1
            }
            seek = { to in audioPlayer?.seek(to) }
            let audioPath: URL? = if let recordingSource = getLoadedFileSource(recordingFile) {
                getAppFilePath(recordingSource.filePath)
            } else {
                nil
            }
            let chatId = chatModel.chatId
            let userId = chatModel.currentUser?.userId
            audioPlayer?.onTimer = {
                playbackTime = $0
                notifyStateChange()
                // Manual check here is needed because when this view is not visible, SwiftUI don't react on stopPreviousRecPlay, chatId and current user changes and audio keeps playing when it should stop
                if (audioPath != nil && chatModel.stopPreviousRecPlay != audioPath) || chatModel.chatId != chatId || chatModel.currentUser?.userId != userId {
                    stopPlayback()
                }
            }
            audioPlayer?.onFinishPlayback = {
                playbackState = .noPlayback
                playbackTime = TimeInterval(0)
                playbackSpeed = .x1
                notifyStateChange()
            }
            // One voice message was paused, then scrolled far from it, started to play another one, drop to stopped state
            if let audioPath, chatModel.stopPreviousRecPlay != audioPath {
                stopPlayback()
            }
        }
        .onChange(of: chatModel.stopPreviousRecPlay) { it in
            if let recordingFileName = getLoadedFileSource(recordingFile)?.filePath,
               chatModel.stopPreviousRecPlay != getAppFilePath(recordingFileName) {
                stopPlayback()
            }
        }
        .onChange(of: playbackSpeed) { speed in
            audioPlayer?.setSpeed(speed)
            notifyStateChange()
        }
        .onChange(of: playbackState) { state in
            allowMenu = state == .paused || state == .noPlayback
            // Notify activeContentPreview in ChatPreviewView that playback is finished
            if state == .noPlayback, let recordingFileName = getLoadedFileSource(recordingFile)?.filePath,
               chatModel.stopPreviousRecPlay == getAppFilePath(recordingFileName) {
                chatModel.stopPreviousRecPlay = nil
            }
        }
        .onChange(of: chatModel.chatId) { _ in
            stopPlayback()
        }
        .onDisappear {
            if sizeMultiplier == 1 && chatModel.chatId == nil {
                stopPlayback()
            }
        }
    }

    private func playbackButton() -> some View {
        let icon = switch playbackState {
        case .noPlayback: "play.fill"
        case .playing: "pause.fill"
        case .paused: "play.fill"
        }
        return playPauseIcon(icon, theme.colors.primary)
            .simultaneousGesture(TapGesture().onEnded { _ in
                switch playbackState {
                case .noPlayback:
                    if let recordingSource = getLoadedFileSource(recordingFile) {
                        startPlayback(recordingSource)
                    }
                case .playing:
                    audioPlayer?.pause()
                    playbackState = .paused
                    notifyStateChange()
                case .paused:
                    audioPlayer?.play()
                    playbackState = .playing
                    notifyStateChange()
                }
            })
    }

    private func playPauseIcon(_ image: String, _ color: Color/* = .accentColor*/) -> some View {
        ZStack {
            Image(systemName: image)
                .resizable()
                .aspectRatio(contentMode: .fit)
                .frame(width: 20 * sizeMultiplier, height: 20 * sizeMultiplier)
                .foregroundColor(color)
                .padding(.leading, image == "play.fill" ? 4 : 0)
                .frame(width: 56 * sizeMultiplier, height: 56 * sizeMultiplier)
                .background(showBackground ? backgroundColor : .clear)
                .clipShape(Circle())
            if recordingTime > 0 {
                ProgressCircle(length: recordingTime, progress: $playbackTime)
                    .frame(width: 53 * sizeMultiplier, height: 53 * sizeMultiplier) // this + ProgressCircle lineWidth = background circle diameter
            }
        }
    }

    private func downloadButton(_ recordingFile: CIFile, _ icon: String) -> some View {
        playPauseIcon(icon, theme.colors.primary)
            .simultaneousGesture(TapGesture().onEnded {
                chatModel.openWhenReceived(recordingFile) { file in
                    if let recordingSource = getLoadedFileSource(file) {
                        startPlayback(recordingSource)
                    }
                }
                Task {
                    if let user = chatModel.currentUser {
                        await receiveFile(user: user, fileId: recordingFile.fileId)
                    }
                }
            })
    }

    func notifyStateChange() {
        if sizeMultiplier != 1 {
            VoiceItemState.smallView[VoiceItemState.id(chat, chatItem)] = VoiceItemState(audioPlayer: audioPlayer, playbackState: playbackState, playbackTime: playbackTime, playbackSpeed: playbackSpeed)
        } else {
            VoiceItemState.chatView[VoiceItemState.id(chat, chatItem)] = VoiceItemState(audioPlayer: audioPlayer, playbackState: playbackState, playbackTime: playbackTime, playbackSpeed: playbackSpeed)
        }
    }

    private struct ProgressCircle: View {
        @EnvironmentObject var theme: AppTheme
        var length: TimeInterval
        @Binding var progress: TimeInterval?

        var body: some View {
            Circle()
                .trim(from: 0, to: ((progress ?? TimeInterval(0)) / length))
                .stroke(
                    theme.colors.primary,
                    style: StrokeStyle(lineWidth: 3)
                )
                .rotationEffect(.degrees(-90))
                .animation(.linear, value: progress)
        }
    }

    private var backgroundColor: Color {
        chatLayout == .terminal ? chatItemFrameContextColor(chatItem, theme) : chatItemFrameColor(chatItem, theme)
    }

    private func fileStatusIcon(_ image: String, _ size: CGFloat) -> some View {
        Image(systemName: image)
            .resizable()
            .aspectRatio(contentMode: .fit)
            .frame(width: size * sizeMultiplier, height: size * sizeMultiplier)
            .foregroundColor(Color(uiColor: .tertiaryLabel))
            .frame(width: 56 * sizeMultiplier, height: 56 * sizeMultiplier)
            .background(showBackground ? backgroundColor : .clear)
            .clipShape(Circle())
    }

    private func loadingIcon() -> some View {
        ProgressView()
            .frame(width: 30 * sizeMultiplier, height: 30 * sizeMultiplier)
            .frame(width: 56 * sizeMultiplier, height: 56 * sizeMultiplier)
            .background(showBackground ? backgroundColor : .clear)
            .clipShape(Circle())
    }

    private func startPlayback(_ recordingSource: CryptoFile) {
        let audioPath = getAppFilePath(recordingSource.filePath)
        let chatId = chatModel.chatId
        let userId = chatModel.currentUser?.userId
        chatModel.stopPreviousRecPlay = audioPath
        audioPlayer = AudioPlayer(
            onTimer: {
                playbackTime = $0
                notifyStateChange()
                // Manual check here is needed because when this view is not visible, SwiftUI don't react on stopPreviousRecPlay, chatId and current user changes and audio keeps playing when it should stop
                if chatModel.stopPreviousRecPlay != audioPath || chatModel.chatId != chatId || chatModel.currentUser?.userId != userId {
                    stopPlayback()
                }
            },
            onFinishPlayback: {
                playbackState = .noPlayback
                playbackTime = TimeInterval(0)
                playbackSpeed = .x1
                notifyStateChange()
            }
        )
        audioPlayer?.start(fileSource: recordingSource, at: playbackTime, speed: playbackSpeed)
        playbackState = .playing
        notifyStateChange()
    }

    private func stopPlayback() {
        audioPlayer?.stop()
        playbackState = .noPlayback
        playbackTime = TimeInterval(0)
        playbackSpeed = .x1
        notifyStateChange()
    }
}

@inline(__always)
func voiceMessageSizeBasedOnSquareSize(_ squareSize: CGFloat) -> CGFloat {
    let squareToCircleRatio = 0.935
    return squareSize + squareSize * (1 - squareToCircleRatio)
}

class VoiceItemState {
    var audioPlayer: AudioPlayer?
    var playbackState: VoiceMessagePlaybackState
    var playbackTime: TimeInterval?
    var playbackSpeed: PlaybackSpeed

    init(audioPlayer: AudioPlayer? = nil, playbackState: VoiceMessagePlaybackState, playbackTime: TimeInterval? = nil, playbackSpeed: PlaybackSpeed) {
        self.audioPlayer = audioPlayer
        self.playbackState = playbackState
        self.playbackTime = playbackTime
        self.playbackSpeed = playbackSpeed
    }

    @inline(__always)
    static func id(_ chat: Chat, _ chatItem: ChatItem) -> String {
        "\(chat.id) \(chatItem.id)"
    }

    @inline(__always)
    static func id(_ chatInfo: ChatInfo, _ chatItem: ChatItem) -> String {
        "\(chatInfo.id) \(chatItem.id)"
    }

    static func stopVoiceInSmallView(_ chatInfo: ChatInfo, _ chatItem: ChatItem) {
        let id = id(chatInfo, chatItem)
        if let item = smallView[id] {
            item.audioPlayer?.stop()
            ChatModel.shared.stopPreviousRecPlay = nil
        }
    }

    static func stopVoiceInChatView(_ chatInfo: ChatInfo, _ chatItem: ChatItem) {
        let id = id(chatInfo, chatItem)
        if let item = chatView[id] {
            item.audioPlayer?.stop()
            ChatModel.shared.stopPreviousRecPlay = nil
        }
    }

    static var smallView: [String: VoiceItemState] = [:]
    static var chatView: [String: VoiceItemState] = [:]
}

struct CIVoiceView_Previews: PreviewProvider {
    static var previews: some View {
        let im = ItemsModel.shared
        let sentVoiceMessage: ChatItem = ChatItem(
            chatDir: .directSnd,
            meta: CIMeta.getSample(1, previewDate, "", .sndSent(sndProgress: .complete), itemEdited: true),
            content: .sndMsgContent(msgContent: .voice(text: "", duration: 30)),
            quotedItem: nil,
            file: CIFile.getSample(fileStatus: .sndComplete)
        )
        let voiceMessageWtFile = ChatItem(
            chatDir: .directRcv,
            meta: CIMeta.getSample(1, previewDate, "", .rcvRead),
            content: .rcvMsgContent(msgContent: .voice(text: "", duration: 30)),
            quotedItem: nil,
            file: nil
        )
        Group {
            let ci1 = previewDated(ChatItem.getVoiceMsgContentSample())
            CIVoiceView(
                chat: Chat.sampleData,
                chatItem: ci1,
                recordingFile: CIFile.getSample(fileName: "voice.m4a", fileSize: 65536, fileStatus: .rcvComplete),
                duration: 30,
                allowMenu: Binding.constant(true)
            )
            .modifier(ChatItemClipped(ci1, tailVisible: true))
            ChatItemView(chat: Chat.sampleData, im: im, chatItem: sentVoiceMessage, scrollToItem: { _ in }, scrollToItemId: Binding.constant(nil), allowMenu: .constant(true)).modifier(ChatItemClipped(sentVoiceMessage, tailVisible: true))
            let ci2 = previewDated(ChatItem.getVoiceMsgContentSample())
            ChatItemView(chat: Chat.sampleData, im: im, chatItem: ci2, scrollToItem: { _ in }, scrollToItemId: Binding.constant(nil), allowMenu: .constant(true)).modifier(ChatItemClipped(ci2, tailVisible: true))
            let ci3 = previewDated(ChatItem.getVoiceMsgContentSample(fileStatus: .rcvTransfer(rcvProgress: 7, rcvTotal: 10)))
            ChatItemView(chat: Chat.sampleData, im: im, chatItem: ci3, scrollToItem: { _ in }, scrollToItemId: Binding.constant(nil), allowMenu: .constant(true)).modifier(ChatItemClipped(ci3, tailVisible: true))
            ChatItemView(chat: Chat.sampleData, im: im, chatItem: voiceMessageWtFile, scrollToItem: { _ in }, scrollToItemId: Binding.constant(nil), allowMenu: .constant(true)).modifier(ChatItemClipped(voiceMessageWtFile, tailVisible: true))
        }
        .previewLayout(.fixed(width: 360, height: 360))
    }
}
