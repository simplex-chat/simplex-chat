//
// Created by Avently on 19.12.2022.
// Copyright (c) 2022 SimpleX Chat. All rights reserved.
//
// Spec: spec/client/chat-view.md

import UIKit
import SwiftUI
import SimpleXChat

// Spec: spec/client/chat-view.md#AnimatedImageView
class AnimatedImageView: UIView {
    static var appInBackground: () -> Bool = { UIApplication.shared.applicationState == .background }
    private let imageView = UIImageView()
    private var picture: LoadedPicture
    private var scope: PictureScope
    private var playback: AnimationPlayback?
    private var observers: [NSObjectProtocol] = []

    init(picture: LoadedPicture, contentMode: UIView.ContentMode, scope: PictureScope = appPictureScope) {
        self.picture = picture
        self.scope = scope
        super.init(frame: .zero)
        imageView.image = picture.image
        imageView.contentMode = contentMode
        addSubview(imageView)
        observers = [
            NotificationCenter.default.addObserver(forName: UIApplication.didEnterBackgroundNotification, object: nil, queue: .main) { [weak self] _ in
                self?.stop()
            },
            NotificationCenter.default.addObserver(forName: UIApplication.willEnterForegroundNotification, object: nil, queue: .main) { [weak self] _ in
                self?.start()
            }
        ]
    }

    required init?(coder: NSCoder) {
        fatalError("Not implemented")
    }

    deinit {
        observers.forEach(NotificationCenter.default.removeObserver)
    }

    override func layoutSubviews() {
        super.layoutSubviews()
        imageView.frame = bounds
    }

    override func didMoveToWindow() {
        super.didMoveToWindow()
        if window == nil {
            stop()
        } else if !AnimatedImageView.appInBackground() {
            start()
        }
    }

    func update(_ picture: LoadedPicture, contentMode: UIView.ContentMode, scope: PictureScope) {
        imageView.contentMode = contentMode
        self.scope = scope
        if picture.source != self.picture.source {
            stop()
            self.picture = picture
            imageView.image = picture.image
            if !AnimatedImageView.appInBackground() {
                start()
            }
        }
    }

    private func start() {
        if window != nil && playback == nil {
            AnimationSlots.shared.request(self)
        }
    }

    fileprivate func play() {
        let playback = AnimationPlayback(picture.source, scope)
        self.playback = playback
        playback.start(show: { [weak self] image in
            self?.imageView.image = image
        }, ended: { [weak self, weak playback] in
            if let self, let playback, self.playback === playback {
                self.playback = nil
                AnimationSlots.shared.release()
            }
        })
    }

    private func stop() {
        if let playback {
            playback.cancel()
            self.playback = nil
            AnimationSlots.shared.release()
        } else {
            AnimationSlots.shared.cancel(self)
        }
    }
}

private let MAX_PLAYING_ANIMATIONS = 5

private final class AnimationSlots {
    static let shared = AnimationSlots()
    private var playing = 0
    private var waiting: [WeakAnimatedImageView] = []

    func request(_ view: AnimatedImageView) {
        if playing < MAX_PLAYING_ANIMATIONS {
            playing += 1
            view.play()
        } else if !waiting.contains(where: { $0.view === view }) {
            waiting.append(WeakAnimatedImageView(view: view))
        }
    }

    func release() {
        playing -= 1
        while playing < MAX_PLAYING_ANIMATIONS && !waiting.isEmpty {
            if let view = waiting.removeFirst().view, view.window != nil {
                playing += 1
                view.play()
            }
        }
    }

    func cancel(_ view: AnimatedImageView) {
        waiting.removeAll { $0.view == nil || $0.view === view }
    }
}

private struct WeakAnimatedImageView {
    weak var view: AnimatedImageView?
}

private let MAX_UNSPECIFIED_FRAME_DURATION_MS = 10
private let DEFAULT_FRAME_DURATION_MS = 100
private let MIN_FRAME_DURATION_MS = 20
private let MAX_FRAME_DECODE_MS = 100
private let MAX_WAITED_FRAME_COST_MS = 10 * MAX_FRAME_DECODE_MS
private let SLOW_FRAME_COST = 2
private let MAX_SLOW_FRAME_DEBT = 4

private final class AnimationPlayback {
    private let source: PictureSource
    private let scope: PictureScope
    private let queue = DispatchQueue(label: "chat.simplex.app.animation", qos: .userInitiated)
    private let lock = NSLock()
    private var cancelled = false
    private var frames: PictureFrames?
    private var pending: DispatchWorkItem?

    init(_ source: PictureSource, _ scope: PictureScope) {
        self.source = source
        self.scope = scope
    }

    func start(show: @escaping (UIImage) -> Void, ended: @escaping () -> Void) {
        queue.async { [self] in
            guard !isCancelled, let opened = openAnimation(source, in: scope) else {
                DispatchQueue.main.async(execute: ended)
                return
            }
            frames = opened
            playFrame(frame: 0, loopsLeft: opened.loopCount, debt: 0, show: show, ended: ended)
        }
    }

    func cancel() {
        lock.lock()
        cancelled = true
        lock.unlock()
        queue.async { [self] in
            close()
        }
    }

    private func close() {
        pending?.cancel()
        pending = nil
        frames = nil
    }

    private var isCancelled: Bool {
        lock.lock()
        defer { lock.unlock() }
        return cancelled
    }

    private func playFrame(frame: Int, loopsLeft: Int, debt: Int, show: @escaping (UIImage) -> Void, ended: @escaping () -> Void) {
        guard !isCancelled, let frames else { return }
        let started = DispatchTime.now().uptimeNanoseconds
        guard let next = frames.nextFrame() else {
            close()
            DispatchQueue.main.async(execute: ended)
            return
        }
        let costMs = Int((DispatchTime.now().uptimeNanoseconds - started) / 1_000_000)
        let debt = slowFrameDebt(debt, tooSlow: costMs > MAX_FRAME_DECODE_MS)
        let image = UIImage(cgImage: next.image)
        DispatchQueue.main.async { [weak self] in
            if self?.isCancelled == false { show(image) }
        }
        let lastFrame = frame + 1 == frames.frameCount
        if animationStops(debt: debt, costMs: costMs, lastFrame: lastFrame, loopsLeft: loopsLeft) {
            close()
            DispatchQueue.main.async(execute: ended)
            return
        }
        let wait = frameWait(frameDuration(next.durationMs), costMs)
        let step = DispatchWorkItem { [self] in
            playFrame(frame: lastFrame ? 0 : frame + 1, loopsLeft: lastFrame && loopsLeft > 0 ? loopsLeft - 1 : loopsLeft, debt: debt, show: show, ended: ended)
        }
        pending = step
        queue.asyncAfter(deadline: .now() + .milliseconds(wait), execute: step)
    }
}

func frameDuration(_ declaredMs: Int) -> Int {
    declaredMs <= MAX_UNSPECIFIED_FRAME_DURATION_MS ? DEFAULT_FRAME_DURATION_MS : max(declaredMs, MIN_FRAME_DURATION_MS)
}

func frameWait(_ delayMs: Int, _ costMs: Int) -> Int {
    max(delayMs, min(costMs, MAX_WAITED_FRAME_COST_MS))
}

func slowFrameDebt(_ debt: Int, tooSlow: Bool) -> Int {
    max(0, debt + (tooSlow ? SLOW_FRAME_COST : -1))
}

func animationStops(debt: Int, costMs: Int, lastFrame: Bool, loopsLeft: Int) -> Bool {
    debt >= MAX_SLOW_FRAME_DEBT || costMs > MAX_WAITED_FRAME_COST_MS || (lastFrame && loopsLeft == 1)
}

struct AnimatedPictureView: UIViewRepresentable {
    private let picture: LoadedPicture
    private let contentMode: UIView.ContentMode

    init(picture: LoadedPicture, contentMode: UIView.ContentMode = .scaleAspectFit) {
        self.picture = picture
        self.contentMode = contentMode
    }

    func makeUIView(context: Context) -> AnimatedImageView {
        AnimatedImageView(picture: picture, contentMode: contentMode, scope: context.environment.pictureScope)
    }

    func updateUIView(_ imageView: AnimatedImageView, context: Context) {
        imageView.update(picture, contentMode: contentMode, scope: context.environment.pictureScope)
    }
}
