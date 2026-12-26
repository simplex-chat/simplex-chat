//
//  ImagePicker.swift
//  SimpleX
//
//  Created by Evgeny on 23/03/2022.
//  Copyright © 2022 SimpleX Chat. All rights reserved.
//

import SwiftUI
import PhotosUI
import SimpleXChat

struct LibraryImagePicker: View {
    @Binding var image: String?
    var didFinishPicking: (_ didSelectImage: Bool) async -> Void
    @State var mediaAdded = false

    var body: some View {
        LibraryMediaListPicker(addMedia: addMedia, selectionLimit: 1, pictureMaxSize: nil, square: true, unknownFormatAlert: pictureFormatCannotBeUsedAlert(), didFinishPicking: didFinishPicking)
    }

    private func addMedia(_ content: UploadContent) async {
        if mediaAdded { return }
        let picked: String?
        switch content {
        case let .preparedImage(_, preview): picked = preview
        case let .animatedImage(url, preview), let .animationFile(url, preview):
            removeFile(url)
            picked = preview
        case let .simpleImage(image), let .video(image, _, _): picked = await resizeImageToStrSize(cropToSquare(image), maxDataSize: 12500)
        }
        await MainActor.run {
            mediaAdded = true
            image = picked
        }
    }
}

struct LibraryMediaListPicker: UIViewControllerRepresentable {
    typealias UIViewControllerType = PHPickerViewController
    var addMedia: (_ content: UploadContent) async -> Void
    var selectionLimit: Int
    var filter: PHPickerFilter = .any(of: [.images, .videos])
    var pictureMaxSize: Int64? = MAX_IMAGE_SIZE
    var square = false
    var unknownFormatAlert = pictureFormatCannotBeAddedAlert()
    var finishedPreprocessing: () -> Void = {}
    var didFinishPicking: (_ didSelectItems: Bool) async -> Void

    class Coordinator: PHPickerViewControllerDelegate {
        let parent: LibraryMediaListPicker
        let dispatchQueue = DispatchQueue(label: "chat.simplex.app.LibraryMediaListPicker")

        init(_ parent: LibraryMediaListPicker) {
            self.parent = parent
        }

        func picker(_ picker: PHPickerViewController, didFinishPicking results: [PHPickerResult]) {
            Task {
                await parent.didFinishPicking(!results.isEmpty)
                if results.isEmpty { return }
                for r in results {
                    await loadItem(r.itemProvider)
                }
                parent.finishedPreprocessing()
            }
        }

        private func loadItem(_ p: NSItemProvider) async {
            logger.debug("LibraryMediaListPicker result")
            if p.hasItemConformingToTypeIdentifier(UTType.movie.identifier) {
                if let video = await loadVideo(p) {
                    await self.parent.addMedia(video)
                    logger.debug("LibraryMediaListPicker: added video")
                }
            } else if p.hasItemConformingToTypeIdentifier(UTType.data.identifier) {
                if let img = await loadImageData(p) {
                    await self.parent.addMedia(img)
                    logger.debug("LibraryMediaListPicker: added image")
                }
            }
        }

        private func loadImageData(_ p: NSItemProvider) async -> UploadContent? {
            await withCheckedContinuation { cont in
                loadFileURL(p, type: imageFileType(p)) { url in
                    if let url = url {
                        let img = UploadContent.loadImageFileFromURL(url: url, maxSize: self.parent.pictureMaxSize, square: self.parent.square, unknownFormatAlert: self.parent.unknownFormatAlert)
                        cont.resume(returning: img)
                    } else {
                        cont.resume(returning: nil)
                    }
                }
            }
        }

        private func imageFileType(_ p: NSItemProvider) -> UTType {
            let original = p.hasItemConformingToTypeIdentifier(UTType.png.identifier) || p.hasItemConformingToTypeIdentifier(UTType.gif.identifier)
            return original || !p.hasItemConformingToTypeIdentifier(UTType.jpeg.identifier) ? UTType.data : UTType.jpeg
        }

        private func loadVideo(_ p: NSItemProvider) async -> UploadContent? {
            await withCheckedContinuation { cont in
                loadFileURL(p, type: UTType.movie) { url in
                    if let url = url  {
                        let tempUrl = URL(fileURLWithPath: generateNewFileName(getTempFilesDirectory().path + "/" + "rawvideo", url.pathExtension, fullPath: true))
                        let convertedVideoUrl = URL(fileURLWithPath: generateNewFileName(getTempFilesDirectory().path + "/" + "video", "mp4", fullPath: true))
                        do {
//                          logger.debug("LibraryMediaListPicker copyItem \(url) to \(tempUrl)")
                            try FileManager.default.copyItem(at: url, to: tempUrl)
                        } catch let err {
                            logger.error("LibraryMediaListPicker copyItem error: \(err.localizedDescription)")
                            return cont.resume(returning: nil)
                        }
                        Task {
                            let success = await makeVideoQualityLower(tempUrl, outputUrl: convertedVideoUrl)
                            try? FileManager.default.removeItem(at: tempUrl)
                            if success {
                                _ = ChatModel.shared.filesToDelete.insert(convertedVideoUrl)
                                let video = UploadContent.loadVideoFromURL(url: convertedVideoUrl)
                                return cont.resume(returning: video)
                            }
                            try? FileManager.default.removeItem(at: convertedVideoUrl)
                            cont.resume(returning: nil)
                        }
                    }
                }
            }
        }

        private func loadFileURL(_ p: NSItemProvider, type: UTType, completion: @escaping (URL?) -> Void) {
            p.loadFileRepresentation(forTypeIdentifier: type.identifier) { url, err in
                if let err = err {
                    logger.error("LibraryMediaListPicker loadFileURL error: \(err.localizedDescription)")
                    completion(nil)
                } else {
                    completion(url)
                }
            }
        }
    }

    func makeCoordinator() -> Coordinator {
        Coordinator(self)
    }

    func makeUIViewController(context: Context) -> PHPickerViewController {
        var config = PHPickerConfiguration()
        config.filter = filter
        config.selectionLimit = selectionLimit
        config.selection = .ordered
        config.preferredAssetRepresentationMode = .current
        let controller = PHPickerViewController(configuration: config)
        controller.delegate = context.coordinator
        return controller
    }

    func updateUIViewController(_ uiViewController: PHPickerViewController, context: Context) {

    }
}

func pastedProfileImage() async -> String? {
    guard let type = UIPasteboard.general.types.first(where: { UTType($0)?.conforms(to: .image) == true }),
          let data = UIPasteboard.general.data(forPasteboardType: type) else { return nil }
    let url = URL(fileURLWithPath: generateNewFileName(getTempFilesDirectory().path + "/" + "image", "data", fullPath: true))
    do {
        try data.write(to: url)
    } catch let err {
        logger.error("pastedProfileImage write error: \(err.localizedDescription)")
        return nil
    }
    defer { try? FileManager.default.removeItem(at: url) }
    switch preparePicture(url, square: true, maxSize: nil, previewMaxSize: 12500) {
    case let .prepared(_, preview), let .animation(preview), let .animationBeyondOthers(preview):
        return preview
    case .unsupported:
        if let image = UIImage(data: data) {
            return await resizeImageToStrSize(cropToSquare(image), maxDataSize: 12500)
        }
        return nil
    case .unknownFormat:
        AlertManager.shared.showAlert(pictureFormatCannotBeUsedAlert())
        return nil
    case .tooLarge, .refused, .transient:
        AlertManager.shared.showAlertMsg(title: "Decoding error", message: "The image cannot be decoded. Please, try a different image or contact developers.")
        return nil
    }
}

func pictureFormatCannotBeUsedAlert() -> Alert {
    mkAlert(
        title: "This picture format can't be used",
        message: "Choose a picture in another format."
    )
}

struct CameraImageListPicker: View {
    @Binding var images: [UploadContent]
    @State var image: UIImage?

    var body: some View {
        CameraImagePicker(image: $image)
            .onChange(of: image) { img in
                if let img = img {
                    images = [UploadContent.simpleImage(image: img)]
                } else {
                    images = []
                }
            }
    }
}

struct CameraImagePicker: UIViewControllerRepresentable {
    @Environment(\.presentationMode) var presentationMode
    @Binding var image: UIImage?

    class Coordinator: NSObject, UINavigationControllerDelegate, UIImagePickerControllerDelegate {
        let parent: CameraImagePicker

        init(_ parent: CameraImagePicker) {
            self.parent = parent
        }

        func imagePickerController(_ picker: UIImagePickerController,
                                   didFinishPickingMediaWithInfo info: [UIImagePickerController.InfoKey: Any]) {
            if let uiImage = info[.originalImage] as? UIImage {
                parent.image = uiImage
            }
            parent.presentationMode.wrappedValue.dismiss()
        }
    }

    func makeCoordinator() -> Coordinator {
        Coordinator(self)
    }

    func makeUIViewController(context: UIViewControllerRepresentableContext<CameraImagePicker>) -> UIImagePickerController {
        let picker = UIImagePickerController()
        picker.sourceType = .camera
        picker.allowsEditing = false
        picker.delegate = context.coordinator
        return picker
    }

    func updateUIViewController(_ uiViewController: UIImagePickerController, context: UIViewControllerRepresentableContext<CameraImagePicker>) {

    }
}
