//
//  FullScreenImageView.swift
//  SimpleX (iOS)
//
//  Created by Evgeny on 08/10/2022.
//  Copyright © 2022 SimpleX Chat. All rights reserved.
//
// Spec: spec/client/chat-view.md

import SwiftUI
import SimpleXChat
import AVKit

// Spec: spec/client/chat-view.md#FullScreenMediaView
struct FullScreenMediaView: View {
    @EnvironmentObject var m: ChatModel
    @Environment(\.pictureScope) private var pictureScope
    @Environment(\.displayScale) private var displayScale
    @State var chatItem: ChatItem
    var scrollToItem: ((ChatItem.ID) -> Void)?
    @State var image: LoadedPicture?
    @State var player: AVPlayer? = nil
    @State var url: URL? = nil
    @Binding var showView: Bool
    @State private var showNext = false
    @State private var nextImage: LoadedPicture?
    @State private var nextPlayer: AVPlayer?
    @State private var nextURL: URL?
    @State private var scrolling = false
    @State private var offset: CGFloat = 0
    @State private var nextOffset: CGFloat = 0
    @State private var zoom: CGFloat = 1
    @State private var wholeLoading: ChatItem.ID?
    @State private var wholeFailed: ChatItem.ID?
    @State private var fileSize: (item: ChatItem.ID, size: CGSize?)?
    @State private var swipedPrevious = false
    @State private var undecodable: ChatItem.ID?

    private struct ScreenRequest: Equatable {
        let item: ChatItem.ID
        let screen: CGSize
    }

    var body: some View {
        GeometryReader(content: mediaScrollView)
    }

    func mediaScrollView(_ g: GeometryProxy) -> some View {
        ZStack {
            Color.black.edgesIgnoringSafeArea(.all)
            if showNext, let nextImage = nextImage {
                if let image = image {
                    imageView(image).offset(x: offset)
                } else if let player = player, let url = url {
                    videoView(player, url).offset(x: offset)
                }
                imageView(nextImage).offset(x: offset + nextOffset)
            } else if showNext, let nextPlayer = nextPlayer, let nextURL = nextURL {
                if let image = image {
                    imageView(image).offset(x: offset)
                } else if let player = player, let url = url {
                    videoView(player, url).offset(x: offset)
                }
                videoView(nextPlayer, nextURL).offset(x: offset + nextOffset)
            } else {
                ZoomableScrollView(onZoom: {
                    zoom = $0
                    loadWholeWhenZoomedPast(screenBox(g))
                }) {
                    if let image = image {
                        imageView(image).environment(\.pictureScope, pictureScope)
                    } else if let player = player, let url = url {
                        videoView(player, url)
                    }
                }
                .id(chatItem.id)
            }
        }
        .onAppear {
            startPlayerAndNotify()
        }
        .onDisappear {
            player?.pause()
        }
        .task(id: ScreenRequest(item: chatItem.id, screen: screenBox(g))) {
            let id = chatItem.id
            let screen = screenBox(g)
            guard case .image = chatItem.content.msgContent else { return }
            if fileSize?.item != id {
                let size = await filePictureSize(chatItem.media, chatItem.file)
                guard chatItem.id == id else { return }
                fileSize = (id, size)
            }
            if screen.width > 0, screen.height > 0, !fills(showNext ? nextImage : image, screen),
               let request = pictureRequest(chatItem.file, box: screen) {
                let full = await loadPicture(request, in: pictureScope)
                guard chatItem.id == id else { return }
                if let full {
                    if undecodable == id {
                        undecodable = nil
                    }
                    if showNext {
                        if !fills(nextImage, screen) {
                            nextImage = full
                        }
                    } else if !fills(image, screen) {
                        image = full
                        loadWholeWhenZoomedPast(screen)
                    }
                } else if !Task.isCancelled, fileFrame(showNext ? nextImage : image) == nil {
                    if let frame = largestCachedPicture(chatItem.file) {
                        if showNext {
                            nextImage = frame
                        } else {
                            image = frame
                        }
                    } else {
                        undecodable = id
                        if !showNext {
                            skipUndecodable(screen)
                        }
                    }
                }
            }
        }
        .gesture(
            DragGesture(minimumDistance: 80)
            .onChanged { gesture in
                let t = gesture.translation
                let w = abs(t.width)
                if t.height > 60 && t.height > w * 2  {
                    showView = false
                    scrollToItem?(chatItem.id)
                } else if w > 60 && w > abs(t.height) * 2 && !scrolling {
                    let previous = t.width > 0
                    let s = g.size.width
                    let id = chatItem.id
                    scrolling = true
                    Task { @MainActor in
                        if let item = await FullScreenMediaView.swipeTarget(m, from: id, previous: previous, in: pictureScope, box: screenBox(g)), chatItem.id == id {
                            var img: LoadedPicture?
                            var url: URL?
                            (chatItem, img, url) = item
                            swipedPrevious = previous
                            undecodable = nil
                            nextImage = img
                            nextPlayer?.pause()
                            if let url = url {
                                nextPlayer = VideoPlayerView.getOrCreatePlayer(url, true)
                            } else {
                                nextPlayer = nil
                            }
                            nextURL = url
                            var toOffset: CGFloat
                            (toOffset, nextOffset) = previous ? (s, -s) : (-s, s)
                            showNext = true
                            withAnimation(.easeIn(duration: 0.2)) {
                                offset = toOffset
                            }
                            DispatchQueue.main.asyncAfter(deadline: .now() + 0.2) {
                                image = nextImage
                                player?.pause()
                                self.url = url
                                if let url = url {
                                    player = VideoPlayerView.getOrCreatePlayer(url, true)
                                    startPlayerAndNotify()
                                } else {
                                    player = nil
                                }
                                showNext = false
                                offset = 0
                                zoom = 1
                                wholeFailed = nil
                                if undecodable == chatItem.id {
                                    skipUndecodable(screenBox(g))
                                }
                            }
                        }
                    }
                }
            }
            .onEnded { _ in scrolling = false }
        )
    }

    private func imageView(_ img: LoadedPicture) -> some View {
        ZStack {
            Color.black
            if let frame = fileFrame(img), frame.animated {
                AnimatedPictureView(picture: frame)
                        .scaledToFit()
            } else {
                Image(uiImage: img.image)
                    .resizable()
                    .scaledToFit()
            }
        }
        .onTapGesture { showView = false } // this is used in full screen view, onTapGesture works
    }

    private func videoView( _ player: AVPlayer, _ url: URL) -> some View {
        VideoPlayerView(player: player, url: url, showControls: true)
    }

    private func screenBox(_ g: GeometryProxy) -> CGSize {
        CGSize(width: g.size.width * displayScale, height: g.size.height * displayScale)
    }

    private func fitted(_ frame: CGSize, _ screen: CGSize) -> CGFloat {
        min(screen.width, screen.height * frame.width / frame.height)
    }

    private func fileFrame(_ picture: LoadedPicture?) -> LoadedPicture? {
        guard let picture, case .file = picture.source else { return nil }
        return picture
    }

    private func fills(_ picture: LoadedPicture?, _ screen: CGSize) -> Bool {
        guard let frame = fileFrame(picture) else { return false }
        return isWhole(frame) || pictureCovers(frame.image.size, screen)
    }

    private func isWhole(_ frame: LoadedPicture) -> Bool {
        frame.animated || frame.decodedWhole || (fileSize?.item == chatItem.id && fileSize?.size == frame.image.size)
    }

    private func skipUndecodable(_ screen: CGSize) {
        let id = chatItem.id
        let previous = swipedPrevious
        Task { @MainActor in
            if let item = await FullScreenMediaView.swipeTarget(m, from: id, previous: previous, in: pictureScope, box: screen), chatItem.id == id {
                (chatItem, image, url) = item
                undecodable = nil
                zoom = 1
            } else if chatItem.id == id {
                showView = false
            }
        }
    }

    private func loadWholeWhenZoomedPast(_ screen: CGSize) {
        guard let image = fileFrame(image) else { return }
        guard zoom * fitted(image.image.size, screen) > image.image.size.width else {
            if wholeFailed == chatItem.id {
                wholeFailed = nil
            }
            return
        }
        guard wholeLoading != chatItem.id, wholeFailed != chatItem.id, !showNext, !isWhole(image), pictureCovers(image.image.size, screen),
              case .image = chatItem.content.msgContent, let request = Self.wholePictureRequest(chatItem.file) else { return }
        let id = chatItem.id
        wholeLoading = id
        Task { @MainActor in
            let whole = await loadPicture(request, in: pictureScope)
            if wholeLoading == id {
                wholeLoading = nil
            }
            if let whole, chatItem.id == id, !showNext {
                self.image = whole
            } else if whole == nil {
                wholeFailed = id
            }
        }
    }

    @MainActor static func swipeTarget(_ m: ChatModel, from id: ChatItem.ID, previous: Bool, in scope: PictureScope, box: CGSize) async -> (ChatItem, LoadedPicture?, URL?)? {
        var id = id
        while var item = m.nextChatItemData(id, previous: previous, map: { chatItemImage($0) }) {
            if case let .image(_, preview) = item.0.content.msgContent, item.1.map({ $0.image.size.width < previewSize(preview, in: scope)?.width ?? 0 }) ?? true {
                if let request = previewRequest(preview) {
                    item.1 = await loadPicture(request, in: scope) ?? item.1
                }
                if item.1 == nil, let request = pictureRequest(item.0.file, box: box) {
                    item.1 = await loadPicture(request, in: scope)
                }
            }
            if item.1 != nil || item.2 != nil { return item }
            id = item.0.id
        }
        return nil
    }

    private static func chatItemImage(_ ci: ChatItem) -> (ChatItem, LoadedPicture?, URL?)? {
        if case let .image(_, preview) = ci.content.msgContent,
           getLoadedFileSource(ci.file) != nil {
            return (ci, largestCachedPicture(ci.file) ?? previewRequest(preview).flatMap(cachedPicture), nil)
        }
        // Currently, video support in gallery is not enabled
         /*else if case .video = ci.content.msgContent,
           let url = getLoadedVideo(ci.file) {
            return (ci, nil, url)
        }*/
        return nil
    }

    private static func wholePictureRequest(_ file: CIFile?) -> PictureRequest? {
        pictureRequest(file, box: CGSize(width: CGFloat.infinity, height: CGFloat.infinity))
    }

    private func startPlayerAndNotify() {
        if let player = player {
            m.stopPreviousRecPlay = url
            player.play()
        }
    }
}
