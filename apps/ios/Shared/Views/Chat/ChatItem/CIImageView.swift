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
    let chatItem: ChatItem
    var scrollToItem: ((ChatItem.ID) -> Void)? = nil
    var preview: UIImage?
    let maxWidth: CGFloat
    var imgWidth: CGFloat?
    var smallView: Bool = false
    @Binding var showFullScreenImage: Bool
    @State private var blurred: Bool = UserDefaults.standard.integer(forKey: DEFAULT_PRIVACY_MEDIA_BLUR_RADIUS) > 0

    private static let failedPlaceholder = UIGraphicsImageRenderer(size: CGSize(width: 4, height: 3)).image { context in
        UIColor.gray.setFill()
        context.fill(CGRect(x: 0, y: 0, width: 4, height: 3))
    }

    private enum Picture {
        case still(UIImage)
        case animated(UIImage, ImageRequest)
        case failed(UIImage, CGSize)
        case undecoded(CGSize)

        var image: UIImage? {
            switch self {
            case let .still(image): image
            case let .animated(image, _): image
            case let .failed(image, _): image
            case .undecoded: nil
            }
        }

        var size: CGSize {
            switch self {
            case let .still(image): image.size
            case let .animated(image, _): image.size
            case let .failed(_, size): size
            case let .undecoded(size): size
            }
        }
    }

    var body: some View {
        let file = chatItem.file
        VStack(alignment: .center, spacing: 6) {
            if let request = loadedImageRequest(file, maxSize: imageSize, scale: displayScale) {
                DecodedImageView(request) { decoded in
                    switch decoded {
                    case let .still(uiImage), let .firstFrameOfAnimation(uiImage), let .firstFrameBeyondReceivedLimits(uiImage): loadedImageView(.still(uiImage))
                    case let .animated(uiImage): loadedImageView(.animated(uiImage, request))
                    case .unsupported, .refused:
                        pictureView(.failed(preview ?? CIImageView.failedPlaceholder, previewPicture?.size ?? CIImageView.failedPlaceholder.size))
                            .simultaneousGesture(TapGesture().onEnded {
                                AlertManager.shared.showAlertMsg(title: "Image cannot be shown")
                            })
                    case nil:
                        if let previewPicture { pictureView(previewPicture) }
                    }
                }
            } else if let previewPicture {
                pictureView(previewPicture)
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
            }
        }
        .onDisappear {
            showFullScreenImage = false
        }
    }

    private var imageSize: CGSize {
        smallView ? CGSize(width: maxWidth * 3, height: maxWidth * 3) : CGSize(width: maxWidth, height: maxWidth * 3)
    }

    private var previewPicture: Picture? {
        if let preview {
            .still(preview)
        } else if case let .image(_, image) = chatItem.content.msgContent, let size = base64ImageSize(image) {
            .undecoded(size)
        } else {
            nil
        }
    }

    private func loadedImageView(_ picture: Picture) -> some View {
        pictureView(picture)
            .fullScreenCover(isPresented: $showFullScreenImage) {
                FullScreenMediaView(chatItem: chatItem, scrollToItem: scrollToItem, image: fullScreenImage(chatItem, picture.image), showView: $showFullScreenImage)
            }
            .if(!blurred) { v in
                v.simultaneousGesture(TapGesture().onEnded { showFullScreenImage = true })
            }
            .onChange(of: m.activeCallViewIsCollapsed) { _ in
                showFullScreenImage = false
            }
    }

    @ViewBuilder private func pictureView(_ picture: Picture) -> some View {
        if smallView {
            smallViewImageView(picture)
        } else {
            imageView(picture).modifier(PrivacyBlur(blurred: $blurred))
        }
    }

    @ViewBuilder private func resizableImage(_ picture: Picture) -> some View {
        switch picture {
        case let .animated(img, request): AnimatedImageView(request: request, first: img)
        case let .still(img), let .failed(img, _): Image(uiImage: img).resizable()
        case .undecoded: Color.clear
        }
    }

    private func imageView(_ picture: Picture) -> some View {
        let size = picture.size
        let w = size.width <= size.height ? maxWidth * 0.75 : maxWidth
        return ZStack(alignment: .topTrailing) {
            resizableImage(picture)
                .scaledToFill()
                .frame(width: w, height: w * heightRatio(size))
                .clipped()
            if case .failed = picture {
                fileIcon("xmark", 10, 13)
            } else if !blurred || !showDownloadButton(chatItem.file?.fileStatus) {
                loadingIndicator()
            }
        }
    }

    private func smallViewImageView(_ picture: Picture) -> some View {
        ZStack(alignment: .topTrailing) {
            resizableImage(picture)
                .aspectRatio(contentMode: .fill)
                .frame(width: maxWidth, height: maxWidth)
            if case .failed = picture {
                fileIcon("xmark", 10, 13)
            } else if chatItem.file?.showStatusIconInSmallView == true {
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

struct CIImageView_Failed_Previews: PreviewProvider {
    static var previews: some View {
        let file = CIFile.getSample(fileName: "absent.jpg", filePath: "absent-preview-image.jpg", fileStatus: .rcvComplete)
        let fileWithoutPreview = CIFile.getSample(fileId: 2, fileName: "absent.jpg", filePath: "absent-image.jpg", fileStatus: .rcvComplete)
        let preview = UIGraphicsImageRenderer(size: CGSize(width: 400, height: 300)).image { context in
            UIColor.systemTeal.setFill()
            context.fill(CGRect(x: 0, y: 0, width: 400, height: 300))
        }
        CIImageView(chatItem: ChatItem.getSample(1, .directRcv, previewDate, "", file: file), preview: preview, maxWidth: 300, showFullScreenImage: .constant(false))
        CIImageView(chatItem: ChatItem.getSample(2, .directRcv, previewDate, "", file: fileWithoutPreview), maxWidth: 300, showFullScreenImage: .constant(false))
    }
}
