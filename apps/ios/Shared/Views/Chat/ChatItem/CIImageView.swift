//
//  CIImageView.swift
//  SimpleX
//
//  Created by JRoberts on 12/04/2022.
//  Copyright © 2022 SimpleX Chat. All rights reserved.
//
// Spec: spec/client/chat-view.md

import SwiftUI
import SimpleXChat

// Spec: spec/client/chat-view.md#CIImageView
struct CIImageView: View {
    @EnvironmentObject var m: ChatModel
    @Environment(\.displayScale) private var displayScale
    @Environment(\.pictureScope) private var pictureScope
    let chatItem: ChatItem
    var scrollToItem: ((ChatItem.ID) -> Void)? = nil
    var preview: String?
    let maxWidth: CGFloat
    var imgWidth: CGFloat?
    var smallView: Bool = false
    @Binding var showFullScreenImage: Bool
    @State private var blurred: Bool = UserDefaults.standard.integer(forKey: DEFAULT_PRIVACY_MEDIA_BLUR_RADIUS) > 0
    @State private var loaded: (item: ChatItem.ID, size: CGSize?)?

    private var loadedSize: CGSize? { loaded?.item == chatItem.id ? loaded?.size : nil }

    var body: some View {
        let file = chatItem.file
        VStack(alignment: .center, spacing: 6) {
            PictureView(pictureRequest(file, box: pictureBox(displayScale))) { picture in
                let animation = picture.animated ? picture : nil
                Group { if smallView { smallViewImageView(picture.image, animation: animation) } else { imageView(picture.image, size: picture.image.size, animation: animation) } }
                .fullScreenCover(isPresented: $showFullScreenImage) {
                    FullScreenMediaView(chatItem: chatItem, scrollToItem: scrollToItem, image: picture, showView: $showFullScreenImage)
                        .modifier(NewPictureScope())
                }
                .if(!smallView) { view in
                    view.modifier(PrivacyBlur(blurred: $blurred))
                }
                .if(!blurred) { v in
                    v.simultaneousGesture(TapGesture().onEnded { showFullScreenImage = true })
                }
                .onChange(of: m.activeCallViewIsCollapsed) { _ in
                    showFullScreenImage = false
                }
            } placeholder: {
                PictureView(previewRequest(preview, box: smallView ? pictureBox(displayScale) : nil)) { previewPicture in
                    let preview = previewPicture.image
                    Group {
                        if smallView {
                            smallViewImageView(preview, animation: nil)
                        } else {
                            imageView(preview, size: mediaSize(chatItem.media, loaded: loadedSize, preview: nil, in: pictureScope) ?? preview.size, animation: nil).modifier(PrivacyBlur(blurred: $blurred))
                        }
                    }
                        .simultaneousGesture(TapGesture().onEnded {
                            if let file = file {
                                switch file.fileStatus {
                                case .rcvInvitation, .rcvAborted:
                                    if let prohibited = file.fileProhibited {
                                        showProhibitedFileAlert(file, prohibited)
                                    } else {
                                        m.openWhenReceived(file) { _ in showFullScreenImage = true }
                                        Task {
                                            if let user = m.currentUser {
                                                await receiveFile(user: user, fileId: file.fileId)
                                            }
                                        }
                                    }
                                case .rcvAccepted:
                                    switch file.fileProtocol {
                                    case .xftp:
                                        AlertManager.shared.showAlertMsg(
                                            title: "Waiting for image",
                                            message: "Image will be received when your contact completes uploading it."
                                        )
                                    case .smp:
                                        AlertManager.shared.showAlertMsg(
                                            title: "Waiting for image",
                                            message: "Image will be received when your contact is online, please wait or check later!"
                                        )
                                    case .local: ()
                                    }
                                case .rcvTransfer: () // ?
                                case .rcvComplete: () // ?
                                case .rcvCancelled: () // TODO
                                case let .rcvError(rcvFileError):
                                    showFileErrorAlert(rcvFileError, file)
                                case let .rcvWarning(rcvFileError):
                                    showFileErrorAlert(rcvFileError, temporary: true)
                                case let .sndError(sndFileError):
                                    showFileErrorAlert(sndFileError)
                                case let .sndWarning(sndFileError):
                                    showFileErrorAlert(sndFileError, temporary: true)
                                default: ()
                                }
                            }
                        })
                } placeholder: {
                    if let size = mediaSize(chatItem.media, loaded: loadedSize, preview: preview, in: pictureScope) {
                        mediaPlaceholder(size, maxWidth: maxWidth, smallView: smallView)
                    }
                } failure: {
                    EmptyView()
                }
            }
        }
        .onDisappear {
            showFullScreenImage = false
        }
        .task(id: file) {
            loaded = (chatItem.id, await loadedPictureSize(chatItem.media, file, in: pictureScope))
        }
    }

    private func pictureBox(_ scale: CGFloat) -> CGSize {
        let ratio = mediaSize(chatItem.media, loaded: loadedSize, preview: preview, in: pictureScope).map { $0.width > 0 ? $0.height / $0.width : 1 }
        if smallView {
            return CGSize(width: maxWidth * scale * max(1, 1 / (ratio ?? 1)), height: maxWidth * scale * max(1, ratio ?? 1))
        }
        return CGSize(width: (ratio ?? 0) >= 1 ? maxWidth * 0.75 * scale : maxWidth * scale, height: .infinity)
    }

    private func imageView(_ img: UIImage, size: CGSize, animation: LoadedPicture?) -> some View {
        let w = size.width <= size.height ? maxWidth * 0.75 : maxWidth
        return ZStack(alignment: .topTrailing) {
            if animation == nil {
                Image(uiImage: img)
                        .resizable()
                        .scaledToFill()
                        .frame(width: w, height: w * heightRatio(size))
                        .clipped()
            } else if let animation {
                AnimatedPictureView(picture: animation, contentMode: .scaleAspectFill)
                        .frame(width: w, height: w * heightRatio(size))
                        .clipped()
            }
            if !blurred || !showDownloadButton(chatItem.file?.fileStatus) {
                loadingIndicator()
            }
        }
    }

    private func smallViewImageView(_ img: UIImage, animation: LoadedPicture?) -> some View {
        ZStack(alignment: .topTrailing) {
            if animation == nil {
                Image(uiImage: img)
                    .resizable()
                    .aspectRatio(contentMode: .fill)
                    .frame(width: maxWidth, height: maxWidth)
            } else if let animation {
                AnimatedPictureView(picture: animation, contentMode: .scaleAspectFill)
                    .frame(width: maxWidth, height: maxWidth)
            }
            if chatItem.file?.showStatusIconInSmallView == true {
                loadingIndicator()
            }
        }
    }

    @ViewBuilder private func loadingIndicator() -> some View {
        if let file = chatItem.file {
            switch file.fileStatus {
            case .sndStored:
                switch file.fileProtocol {
                case .xftp: progressView()
                case .smp: EmptyView()
                case .local: EmptyView()
                }
            case .sndTransfer: progressView()
            case .sndComplete: fileIcon("checkmark", 10, 13)
            case .sndCancelled: fileIcon("xmark", 10, 13)
            case .sndError: fileIcon("xmark", 10, 13)
            case .sndWarning: fileIcon("exclamationmark.triangle.fill", 10, 13)
            case .rcvInvitation: fileIcon(file.expired && fileSizeValid(file) ? "xmark" : "arrow.down", 10, 13)
            case .rcvAccepted: fileIcon("ellipsis", 14, 11)
            case .rcvTransfer: progressView()
            case .rcvAborted: fileIcon("exclamationmark.arrow.circlepath", 14, 11)
            case .rcvComplete: EmptyView()
            case .rcvCancelled: fileIcon("xmark", 10, 13)
            case .rcvError: fileIcon("xmark", 10, 13)
            case .rcvWarning: fileIcon("exclamationmark.triangle.fill", 10, 13)
            case .invalid: fileIcon("questionmark", 10, 13)
            }
        }
    }

    private func fileIcon(_ icon: String, _ size: CGFloat, _ padding: CGFloat) -> some View {
        Image(systemName: icon)
            .resizable()
            .invertedForegroundStyle()
            .aspectRatio(contentMode: .fit)
            .frame(width: size, height: size)
            .padding(padding)
    }

    private func progressView() -> some View {
        ProgressView()
            .progressViewStyle(.circular)
            .frame(width: 20, height: 20)
            .tint(.white)
            .padding(8)
    }

    private func showDownloadButton(_ fileStatus: CIFileStatus?) -> Bool {
        switch fileStatus {
        case .rcvInvitation: true
        case .rcvAborted: true
        default: false
        }
    }
}

func mediaPlaceholder(_ size: CGSize, maxWidth: CGFloat, smallView: Bool) -> some View {
    let w = smallView ? maxWidth : size.width <= size.height ? maxWidth * 0.75 : maxWidth
    return Color.clear.frame(width: w, height: smallView ? maxWidth : w * heightRatio(size))
}
