//
// Created by Avently on 19.12.2022.
// Copyright (c) 2022 SimpleX Chat. All rights reserved.
//
// Spec: spec/client/chat-view.md

import UIKit
import SwiftUI
import SimpleXChat

let MAX_SLOW_FRAME_DEBT = 4
private let MAX_UNSPECIFIED_FRAME_DURATION_MS = 10
private let DEFAULT_FRAME_DURATION_MS = 100
private let MIN_FRAME_DURATION_MS = 20
private let MAX_FRAME_DECODE_MS = 100
private let MAX_WAITED_FRAME_DECODE_MS = 1000
private let SLOW_FRAME_DEBT = 2

// Spec: spec/client/chat-view.md#AnimatedImageView
struct AnimatedImageView: View {
    @ObservedObject private var appSheetState = AppSheetState.shared
    let request: ImageRequest
    let first: UIImage
    @State private var frame: (request: ImageRequest, image: UIImage)?

    var body: some View {
        Image(uiImage: shownFrame)
            .resizable()
            .task(id: appSheetState.scenePhaseActive ? request : nil) {
                if appSheetState.scenePhaseActive {
                    await playAnimation(request) { frame = (request, $0) }
                }
            }
    }

    private var shownFrame: UIImage {
        if let frame, frame.request == request { frame.image } else { first }
    }
}

func frameDuration(_ declaredMs: Int) -> Int {
    declaredMs <= MAX_UNSPECIFIED_FRAME_DURATION_MS ? DEFAULT_FRAME_DURATION_MS : max(declaredMs, MIN_FRAME_DURATION_MS)
}

func frameWait(_ declaredMs: Int, decodedMs: Int) -> Int {
    max(frameDuration(declaredMs), decodedMs)
}

func slowFrameDebt(_ debt: Int, decodedMs: Int) -> Int {
    max(0, debt + (decodedMs > MAX_FRAME_DECODE_MS ? SLOW_FRAME_DEBT : -1))
}

private let animationDecoding: OperationQueue = {
    let queue = OperationQueue()
    queue.maxConcurrentOperationCount = 2
    queue.qualityOfService = .userInitiated
    return queue
}()

private final class DecoderOperation<T>: Operation {
    private let decode: () -> T
    private(set) var result: T?

    init(_ decode: @escaping () -> T) {
        self.decode = decode
    }

    override func main() {
        result = decode()
    }
}

func onAnimationDecoder<T>(_ decode: @escaping () -> T) async -> T? {
    let operation = DecoderOperation(decode)
    return await withTaskCancellationHandler {
        await withCheckedContinuation { cont in
            operation.completionBlock = { cont.resume(returning: operation.result) }
            animationDecoding.addOperation(operation)
        }
    } onCancel: {
        operation.cancel()
    }
}

private func decodeFrame(_ frames: ImageFrames) async -> (frame: ImageFrame, decodedMs: Int)? {
    await onAnimationDecoder { () -> (frame: ImageFrame, decodedMs: Int)? in
        let started = DispatchTime.now()
        return frames.nextFrame().map { (frame: $0, decodedMs: Int((DispatchTime.now().uptimeNanoseconds - started.uptimeNanoseconds) / 1_000_000)) }
    } ?? nil
}

func playAnimation(_ request: ImageRequest, show: @MainActor (UIImage) -> Void) async {
    guard case let .opened(frames)? = await onAnimationDecoder({ openImage(request) }), frames.frameCount > 1 else { return }
    var debt = 0
    var plays = 0
    while true {
        for _ in 0 ..< frames.frameCount {
            if Task.isCancelled { return }
            guard let (frame, decodedMs) = await decodeFrame(frames) else { return }
            await show(UIImage(cgImage: frame.image))
            debt = slowFrameDebt(debt, decodedMs: decodedMs)
            if debt >= MAX_SLOW_FRAME_DEBT || decodedMs > MAX_WAITED_FRAME_DECODE_MS { return }
            try? await Task.sleep(nanoseconds: UInt64(frameWait(frame.durationMs, decodedMs: decodedMs)) * 1_000_000)
        }
        plays += 1
        if frames.loopCount > 0 && plays >= frames.loopCount { return }
        guard await onAnimationDecoder({ frames.rewind() }) != nil else { return }
    }
}
