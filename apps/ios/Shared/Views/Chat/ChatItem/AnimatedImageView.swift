//
// Created by Avently on 19.12.2022.
// Copyright (c) 2022 SimpleX Chat. All rights reserved.
//
// Spec: spec/client/chat-view.md

import UIKit
import SwiftUI
import Combine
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
    var coverage = fullScreenMediaCoverage
    @State private var frame: (request: ImageRequest, image: UIImage)?

    var body: some View {
        Image(uiImage: shownFrame)
            .resizable()
            .task(id: request) {
                await playAnimation(request, coverage: coverage) { frame = (request, $0) }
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
    private var decode: (() -> T)?
    private var result: T?

    init(_ decode: @escaping () -> T) {
        self.decode = decode
    }

    override func main() {
        result = decode?()
    }

    func takeResult() -> T? {
        defer {
            decode = nil
            result = nil
        }
        return result
    }
}

func onAnimationDecoder<T>(_ decode: @escaping () -> T) async -> T? {
    let operation = DecoderOperation(decode)
    return await withTaskCancellationHandler {
        await withCheckedContinuation { cont in
            operation.completionBlock = { cont.resume(returning: operation.takeResult()) }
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

let fullScreenMediaCoverage = AppSheetState.shared.$fullScreenMediaShown.eraseToAnyPublisher()

func playAnimation(_ request: ImageRequest, coverage: AnyPublisher<Bool, Never> = fullScreenMediaCoverage, show: @MainActor (UIImage) -> Void) async {
    var debt = 0
    var plays = 0
    func slowDecodeStops(_ decodedMs: Int) -> Bool {
        debt = slowFrameDebt(debt, decodedMs: decodedMs)
        return debt >= MAX_SLOW_FRAME_DEBT || decodedMs > MAX_WAITED_FRAME_DECODE_MS
    }
    var reopened = false
    func playUntilCovered(_ show: @MainActor (UIImage) -> Void) async -> PlaybackEnd {
        while true {
            if await covered(coverage) { return .covered }
            guard let (opened, openedMs) = await timedDecode({ openImage(request) }),
                  case let .opened(frames) = opened,
                  frames.frameCount > 1
            else { return .ended }
            if reopened, let openedMs, slowDecodeStops(openedMs) { return .ended }
            reopened = true
            var sessionEnded = false
            while !sessionEnded {
                for shown in 0 ..< frames.frameCount {
                    if await covered(coverage) { return .covered }
                    await appActive()
                    if Task.isCancelled { return .ended }
                    guard let (frame, decodedMs) = await timedDecode({ frames.nextFrame() }) else { return .ended }
                    if let frame {
                        await show(UIImage(cgImage: frame.image))
                        if let decodedMs, slowDecodeStops(decodedMs) { return .ended }
                        if await covered(coverage, within: frameWait(frame.durationMs, decodedMs: decodedMs ?? 0)) { return .covered }
                    } else {
                        if let decodedMs, slowDecodeStops(decodedMs) || shown < 2 { return .ended }
                        sessionEnded = true
                        break
                    }
                }
                plays += 1
                if frames.loopCount > 0 && plays >= frames.loopCount { return .ended }
            }
        }
    }
    while true {
        await uncovered(coverage)
        guard await playingAnimations.acquire() else { return }
        let end = await playUntilCovered(show)
        playingAnimations.release()
        if end == .ended { return }
    }
}

private enum PlaybackEnd {
    case covered
    case ended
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
private func covered(_ coverage: AnyPublisher<Bool, Never>) async -> Bool {
    for await covered in coverage.values { return covered }
    return false
}

@MainActor
private func uncovered(_ coverage: AnyPublisher<Bool, Never>) async {
    for await covered in coverage.values where !covered { return }
}

private func covered(_ coverage: AnyPublisher<Bool, Never>, within ms: Int) async -> Bool {
    await withTaskGroup(of: Bool?.self) { group in
        group.addTask {
            try? await Task.sleep(nanoseconds: UInt64(ms) * 1_000_000)
            return false
        }
        group.addTask {
            for await covered in coverage.values where covered { return true }
            return nil
        }
        for await end in group {
            if let end {
                group.cancelAll()
                return end
            }
        }
        return false
    }
}
