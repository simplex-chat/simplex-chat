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
    let request: ImageRequest
    let first: UIImage
    @State private var frame: (request: ImageRequest, image: UIImage)?

    var body: some View {
        Image(uiImage: shownFrame)
            .resizable()
            .task(id: request) {
                await playAnimation(request) { frame = (request, $0) }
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

private func timedDecode<T>(_ decode: @escaping () -> T) async -> (result: T, decodedMs: Int)? {
    await onAnimationDecoder {
        let started = DispatchTime.now()
        let result = decode()
        return (result: result, decodedMs: Int((DispatchTime.now().uptimeNanoseconds - started.uptimeNanoseconds) / 1_000_000))
    }
}

func playAnimation(_ request: ImageRequest, show: @MainActor (UIImage) -> Void) async {
    var debt = 0
    var plays = 0
    func slowDecodeStops(_ decodedMs: Int) -> Bool {
        debt = slowFrameDebt(debt, decodedMs: decodedMs)
        return debt >= MAX_SLOW_FRAME_DEBT || decodedMs > MAX_WAITED_FRAME_DECODE_MS
    }
    var reopened = false
    while true {
        let returns = DecodedImages.shared.foregroundReturns
        guard let (opened, openedMs) = await timedDecode({ openImage(request) }),
              case let .opened(frames) = opened,
              frames.frameCount > 1
        else { return }
        if reopened && DecodedImages.shared.foregroundReturns == returns && slowDecodeStops(openedMs) { return }
        reopened = true
        var sessionEnded = false
        while !sessionEnded {
            for shown in 0 ..< frames.frameCount {
                await appActive()
                if Task.isCancelled { return }
                let returns = DecodedImages.shared.foregroundReturns
                guard let (frame, decodedMs) = await timedDecode({ frames.nextFrame() }) else { return }
                let suspended = DecodedImages.shared.foregroundReturns != returns
                if let frame {
                    await show(UIImage(cgImage: frame.image))
                    if !suspended && slowDecodeStops(decodedMs) { return }
                    try? await Task.sleep(nanoseconds: UInt64(frameWait(frame.durationMs, decodedMs: suspended ? 0 : decodedMs)) * 1_000_000)
                } else {
                    if !suspended && (slowDecodeStops(decodedMs) || shown < 2) { return }
                    sessionEnded = true
                    break
                }
            }
            plays += 1
            if frames.loopCount > 0 && plays >= frames.loopCount { return }
        }
    }
}

@MainActor
private func appActive() async {
    for await active in AppSheetState.shared.$scenePhaseActive.values where active { return }
}
