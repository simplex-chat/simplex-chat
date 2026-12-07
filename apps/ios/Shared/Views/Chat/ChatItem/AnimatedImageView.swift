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
private let MAX_PLAYING_ANIMATIONS = 5

// Spec: spec/client/chat-view.md#AnimatedImageView
struct AnimatedImageView: View {
    let request: ImageRequest
    let first: UIImage
    var inFullScreen = false
    @State private var frame: (request: ImageRequest, image: UIImage)?

    var body: some View {
        Image(uiImage: shownFrame)
            .resizable()
            .task(id: request) {
                await playAnimation(request, inFullScreen: inFullScreen) { frame = (request, $0) }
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

private func timedDecode<T>(_ decode: @escaping () -> T) async -> (result: T, decodedMs: Int?)? {
    let transitions = DecodedImages.shared.backgroundTransitions
    return await onAnimationDecoder {
        let started = DispatchTime.now()
        let result = decode()
        let decodedMs = Int((DispatchTime.now().uptimeNanoseconds - started.uptimeNanoseconds) / 1_000_000)
        return (result: result, decodedMs: DecodedImages.shared.backgroundTransitions == transitions ? decodedMs : nil)
    }
}

func playAnimation(_ request: ImageRequest, inFullScreen: Bool = false, show: @MainActor (UIImage) -> Void) async {
    var debt = 0
    var plays = 0
    func slowDecodeStops(_ decodedMs: Int) -> Bool {
        debt = slowFrameDebt(debt, decodedMs: decodedMs)
        return debt >= MAX_SLOW_FRAME_DEBT || decodedMs > MAX_WAITED_FRAME_DECODE_MS
    }
    var reopened = false
    func playUntilCovered(_ show: @MainActor (UIImage) -> Void) async -> Bool {
        while true {
            if await coveredByFullScreenMedia(inFullScreen) { return true }
            guard let (opened, openedMs) = await timedDecode({ openImage(request) }),
                  case let .opened(frames) = opened,
                  frames.frameCount > 1
            else { return false }
            if reopened, let openedMs, slowDecodeStops(openedMs) { return false }
            reopened = true
            var sessionEnded = false
            while !sessionEnded {
                for shown in 0 ..< frames.frameCount {
                    if await coveredByFullScreenMedia(inFullScreen) { return true }
                    await appActive()
                    if Task.isCancelled { return false }
                    guard let (frame, decodedMs) = await timedDecode({ frames.nextFrame() }) else { return false }
                    if let frame {
                        await show(UIImage(cgImage: frame.image))
                        if let decodedMs, slowDecodeStops(decodedMs) { return false }
                        try? await Task.sleep(nanoseconds: UInt64(frameWait(frame.durationMs, decodedMs: decodedMs ?? 0)) * 1_000_000)
                    } else {
                        if let decodedMs, slowDecodeStops(decodedMs) || shown < 2 { return false }
                        sessionEnded = true
                        break
                    }
                }
                plays += 1
                if frames.loopCount > 0 && plays >= frames.loopCount { return false }
            }
        }
    }
    while true {
        await uncoveredByFullScreenMedia(inFullScreen)
        guard await playingAnimations.acquire() else { return }
        let covered = await playUntilCovered(show)
        playingAnimations.release()
        if !covered { return }
    }
}

private let playingAnimations = AnimationSlots(MAX_PLAYING_ANIMATIONS)

private final class AnimationSlots: @unchecked Sendable {
    private let lock = NSLock()
    private var free: Int
    private var waiting: [(id: UUID, slot: CheckedContinuation<Bool, Never>)] = []

    init(_ count: Int) {
        free = count
    }

    func acquire() async -> Bool {
        let id = UUID()
        return await withTaskCancellationHandler {
            await withCheckedContinuation { slot in
                lock.lock()
                if Task.isCancelled {
                    lock.unlock()
                    slot.resume(returning: false)
                } else if free > 0 {
                    free -= 1
                    lock.unlock()
                    slot.resume(returning: true)
                } else {
                    waiting.append((id, slot))
                    lock.unlock()
                }
            }
        } onCancel: {
            lock.lock()
            let slot = waiting.firstIndex { $0.id == id }.map { waiting.remove(at: $0).slot }
            lock.unlock()
            slot?.resume(returning: false)
        }
    }

    func release() {
        lock.lock()
        if waiting.isEmpty {
            free += 1
            lock.unlock()
        } else {
            let next = waiting.removeFirst().slot
            lock.unlock()
            next.resume(returning: true)
        }
    }
}

@MainActor
private func appActive() async {
    for await active in AppSheetState.shared.$scenePhaseActive.values where active { return }
}

@MainActor
private func coveredByFullScreenMedia(_ inFullScreen: Bool) -> Bool {
    !inFullScreen && AppSheetState.shared.fullScreenMediaShown
}

@MainActor
private func uncoveredByFullScreenMedia(_ inFullScreen: Bool) async {
    if inFullScreen { return }
    for await shown in AppSheetState.shared.$fullScreenMediaShown.values where !shown { return }
}
