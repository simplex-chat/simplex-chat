import Foundation
import SimpleXChat

struct ModelBlock {
    let base: UnsafeRawPointer
    let size: Int
}

protocol AnyModelRoot: AnyObject {
    func changed()
}

class ModelRoot<T>: ObservableObject, AnyModelRoot {
    let type: Int
    private let recordSize: Int
    private let decode: (UnsafeRawPointer) -> T
    private var version = 0
    private var cachedVersion = -1
    private var cached: T?

    init(_ type: Int, _ recordSize: Int, _ decode: @escaping (UnsafeRawPointer) -> T) {
        self.type = type
        self.recordSize = recordSize
        self.decode = decode
        ModelStore.roots[type] = self
    }

    var value: T? {
        assert(Thread.isMainThread)
        if version != cachedVersion {
            cached = ModelStore.block(type, 0).flatMap { $0.size >= recordSize ? decode($0.base) : nil }
            cachedVersion = version
        }
        return cached
    }

    func changed() {
        objectWillChange.send()
        version += 1
    }
}

final class SubsTotalModel: ModelRoot<SubsTotal> {
    static let shared = SubsTotalModel(Int(CHAT_MODEL_TYPE_SUBS_TOTAL), MemoryLayout<chat_model_subs_total>.size, SubsTotalModel.decode)

    static func decode(_ p: UnsafeRawPointer) -> SubsTotal {
        let t = p.load(as: chat_model_subs_total.self)
        return SubsTotal(subs: SMPServerSubs(ssActive: Int(t.subs.active), ssPending: Int(t.subs.pending)), hasSession: t.has_session != 0)
    }
}

enum ModelStore {
    static var roots: [Int: AnyModelRoot] = [:]

    static func registerWake() {
        chat_model_wake_main_queue { _ in ModelStore.swap() }
    }

    static func swap() {
        assert(Thread.isMainThread)
        guard chat_model_swap() == 1 else { return }
        var count: Int32 = 0
        guard let keys = chat_model_notified(&count) else { return }
        let p = UnsafeRawPointer(keys)
        for i in 0..<Int(count) {
            roots[Int(p.load(fromByteOffset: i * 16, as: UInt32.self))]?.changed()
        }
    }

    static func block(_ type: Int, _ id: Int64) -> ModelBlock? {
        var size: Int32 = 0
        guard let p = chat_model_front_block(Int32(type), id, &size) else { return nil }
        return ModelBlock(base: UnsafeRawPointer(p), size: Int(size))
    }
}
