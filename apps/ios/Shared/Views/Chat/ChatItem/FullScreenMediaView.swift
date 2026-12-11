//
//  FullScreenImageView.swift
//  SimpleX (iOS)
//
//  Created by Evgeny on 08/10/2022.
//  Copyright © 2022 SimpleX Chat. All rights reserved.
//
// Spec: spec/client/chat-view.md

import SwiftUI
import Combine
import SimpleXChat
import AVKit

struct FullScreenImage {
    let request: ImageRequest
    let placeholder: UIImage?
}

func fullImageRequest(_ file: CIFile?) -> ImageRequest? {
    loadedImageRequest(file, maxSize: CGSize(width: MAX_IMAGE_DIMENSION, height: MAX_IMAGE_DIMENSION), scale: 1)
}

func fullScreenImage(_ ci: ChatItem, _ placeholder: UIImage?) -> FullScreenImage? {
    fullImageRequest(ci.file).map { FullScreenImage(request: $0, placeholder: placeholder) }
}

// Spec: spec/client/chat-view.md#FullScreenMediaView
struct FullScreenMediaView: View {
    @EnvironmentObject var m: ChatModel
    @State var chatItem: ChatItem
    var scrollToItem: ((ChatItem.ID) -> Void)?
    @State var image: FullScreenImage?
    @State var player: AVPlayer? = nil
    @State var url: URL? = nil
    @Binding var showView: Bool
    @State private var showNext = false
    @State private var nextImage: FullScreenImage?
    @State private var nextPlayer: AVPlayer?
    @State private var nextURL: URL?
    @State private var scrolling = false
    @State private var offset: CGFloat = 0
    @State private var nextOffset: CGFloat = 0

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
                ZoomableScrollView {
                    if let image = image {
                        imageView(image)
                    } else if let player = player, let url = url {
                        videoView(player, url)
                    }
                }
            }
        }
        .onAppear {
            AppSheetState.shared.fullScreenMediaShown = true
            startPlayerAndNotify()
        }
        .onDisappear {
            AppSheetState.shared.fullScreenMediaShown = false
            player?.pause()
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
                    scrolling = true
                    if let item = m.nextChatItemData(chatItem.id, previous: previous, map: chatItemImage) {
                        var img: FullScreenImage?
                        var url: URL?
                        (chatItem, img, url) = item
                        nextImage = img
                        nextPlayer?.pause()
                        if let url = url {
                            nextPlayer = VideoPlayerView.getOrCreatePlayer(url, true)
                        } else {
                            nextPlayer = nil
                        }
                        nextURL = url
                        let s = g.size.width
                        var toOffset: CGFloat
                        (toOffset, nextOffset) = previous ? (s, -s) : (-s, s)
                        showNext = true
                        withAnimation(.easeIn(duration: 0.2)) {
                            offset = toOffset
                        }
                        DispatchQueue.main.asyncAfter(deadline: .now() + 0.2) {
                            image = img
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
                        }
                    }
                }
            }
            .onEnded { _ in scrolling = false }
        )
    }

    private func imageView(_ img: FullScreenImage) -> some View {
        ZStack {
            Color.black
            DecodedImageView(img.request) { decoded in
                switch decoded {
                case let .animated(first):
                    AnimatedImageView(request: img.request, first: first, coverage: Just(false).eraseToAnyPublisher())
                        .scaledToFit()
                case .unsupported, .refused:
                    Text("Image cannot be shown")
                        .foregroundColor(.white)
                case let .still(image), let .firstFrameOfAnimation(image), let .firstFrameBeyondReceivedLimits(image):
                    Image(uiImage: image)
                        .resizable()
                        .scaledToFit()
                case nil:
                    if let placeholder = img.placeholder {
                        Image(uiImage: placeholder)
                            .resizable()
                            .scaledToFit()
                    }
                }
            }
        }
        .onTapGesture { showView = false } // this is used in full screen view, onTapGesture works
    }

    private func videoView( _ player: AVPlayer, _ url: URL) -> some View {
        VideoPlayerView(player: player, url: url, showControls: true)
    }

    private func chatItemImage(_ ci: ChatItem) -> (ChatItem, FullScreenImage?, URL?)? {
        if case let .image(_, preview) = ci.content.msgContent,
           let img = fullScreenImage(ci, cachedImageFromBase64(preview)) {
            return (ci, img, nil)
        }
        // Currently, video support in gallery is not enabled
         /*else if case .video = ci.content.msgContent,
           let url = getLoadedVideo(ci.file) {
            return (ci, nil, url)
        }*/
        return nil
    }

    private func startPlayerAndNotify() {
        if let player = player {
            m.stopPreviousRecPlay = url
            player.play()
        }
    }
}

struct FullScreenMediaView_Failed_Previews: PreviewProvider {
    static var previews: some View {
        let item = ChatItem.getSample(1, .directRcv, previewDate, "", file: CIFile.getSample(fileName: "absent.jpg", filePath: "absent-full-image.jpg", fileStatus: .rcvComplete))
        FullScreenMediaView(chatItem: item, image: fullScreenImage(item, nil), showView: .constant(true))
    }
}
