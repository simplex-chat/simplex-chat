import Foundation
import QuartzCore
import SimpleXChat

protocol AnyModelRoot: AnyObject {
    var type: Int { get }
    func update(_ p: UnsafeRawPointer?, _ size: Int, _ zone: Int64)
}

class ModelRoot<T>: ObservableObject, AnyModelRoot {
    let type: Int
    private let recordSize: Int
    private let decode: (UnsafeRawPointer) -> T
    @Published private(set) var value: T?

    init(_ type: Int, _ recordSize: Int, _ decode: @escaping (UnsafeRawPointer) -> T) {
        self.type = type
        self.recordSize = recordSize
        self.decode = decode
        ModelStore.roots[type] = self
    }

    func update(_ p: UnsafeRawPointer?, _ size: Int, _ zone: Int64) {
        if let p, size >= recordSize, zone == 0 {
            value = decode(p)
        } else {
            value = nil
        }
    }
}

final class SubsTotalModel: ModelRoot<SubsTotal> {
    static let shared = SubsTotalModel(Int(CHAT_MODEL_TYPE_SUBS_TOTAL), MemoryLayout<chat_model_subs_total>.size, SubsTotalModel.decode)

    static func decode(_ p: UnsafeRawPointer) -> SubsTotal {
        let t = p.load(as: chat_model_subs_total.self)
        return SubsTotal(subs: SMPServerSubs(ssActive: Int(t.subs.active), ssPending: Int(t.subs.pending)), hasSession: t.has_session != 0)
    }
}

final class ModelObservation: ObservableObject {
    private let type: Int

    init(_ root: AnyModelRoot) {
        type = root.type
        DispatchQueue.main.async { [type] in ModelStore.observe(type) }
    }

    deinit {
        DispatchQueue.main.async { [type] in ModelStore.unobserve(type) }
    }
}

enum ModelStore {
    static var roots: [Int: AnyModelRoot] = [:]
    static let passBudgetNs: UInt64 = 4_000_000
    private static let frames = ModelFrames()

    static func registerWake() {
        chat_model_wake_main_queue { _ in ModelStore.requestPass() }
    }

    static func observe(_ type: Int) {
        assert(Thread.isMainThread)
        var reads: UnsafePointer<chat_model_read>?
        var count: Int32 = 0
        if read(chat_model_observe(UInt32(type), 0, &reads, &count), reads, Int(count)) { requestPass() }
    }

    static func unobserve(_ type: Int) {
        assert(Thread.isMainThread)
        if modelUnobserve(UInt32(type), 0) == 0 { roots[type]?.update(nil, 0, 0) }
    }

    static func setRendering(_ rendering: Bool) {
        assert(Thread.isMainThread)
        chat_model_set_rendering(rendering ? 1 : 0)
    }

    static func requestPass() {
        assert(Thread.isMainThread)
        frames.link.isPaused = false
    }

    static func pass() -> Bool {
        assert(Thread.isMainThread)
        var reads: UnsafePointer<chat_model_read>?
        var count: Int32 = 0
        return read(chat_model_pass_begin(&reads, &count), reads, Int(count))
    }

    static func read(_ r: Int32, _ reads: UnsafePointer<chat_model_read>?, _ count: Int) -> Bool {
        var decoded = 0
        defer { modelPassEnd(Int32(decoded)) }
        let start = DispatchTime.now().uptimeNanoseconds
        while decoded < count, let rd = reads?[decoded], decoded == 0 || DispatchTime.now().uptimeNanoseconds - start < passBudgetNs {
            let chunk = rd.size > 0 ? modelChunk(rd.type, rd.chunk) : nil
            roots[Int(rd.type)]?.update(chunk.map { $0 + Int(rd.off) }, Int(rd.size), rd.zone)
            decoded += 1
        }
        return r == 1 || decoded < count
    }
}

var modelChunk: (UInt32, UInt32) -> UnsafeRawPointer? = { type, chunk in
    var size: Int32 = 0
    return chat_model_chunk(type, chunk, &size).map { UnsafeRawPointer($0) }
}

var modelPassEnd: (Int32) -> Void = { chat_model_pass_end($0) }

var modelUnobserve: (UInt32, Int64) -> Int32 = { chat_model_unobserve($0, $1) }

private final class ModelFrames: NSObject {
    lazy var link: CADisplayLink = {
        let link = CADisplayLink(target: self, selector: #selector(frame))
        link.isPaused = true
        link.add(to: .main, forMode: .common)
        return link
    }()

    @objc private func frame() {
        link.isPaused = !ModelStore.pass()
    }
}
