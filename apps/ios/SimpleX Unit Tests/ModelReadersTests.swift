import XCTest
@testable import SimpleX
@testable import SimpleXChat

final class ModelReadersTests: XCTestCase {
    func testSubsTotalStructReadsEachRecordedBlock() throws {
        let fixture = try XCTUnwrap(fixtureJSON("model/subs-total") as? [String: Any])
        let values = try XCTUnwrap(fixture["values"] as? [[String: Any]])
        XCTAssertEqual(values.count, 3)
        for value in values {
            let block = try XCTUnwrap(Data(base64Encoded: try XCTUnwrap(value["block"] as? String)))
            let expected = try JSONDecoder().decode(SubsTotal.self, from: JSONSerialization.data(withJSONObject: try XCTUnwrap(value["json"])))
            XCTAssertGreaterThanOrEqual(block.count, MemoryLayout<chat_model_subs_total>.size)
            let p = UnsafeMutableRawPointer.allocate(byteCount: block.count, alignment: 16)
            defer { p.deallocate() }
            block.copyBytes(to: p.assumingMemoryBound(to: UInt8.self), count: block.count)
            let t = SubsTotalModel.decode(UnsafeRawPointer(p))
            XCTAssertEqual(t.subs.ssActive, expected.subs.ssActive)
            XCTAssertEqual(t.subs.ssPending, expected.subs.ssPending)
            XCTAssertEqual(t.hasSession, expected.hasSession)
        }
    }
}

final class ModelStoreTests: XCTestCase {
    private let chunk = modelChunk
    private let passEnd = modelPassEnd
    private let unobserve = modelUnobserve
    private let slowType = 1

    override func tearDown() {
        modelChunk = chunk
        modelPassEnd = passEnd
        modelUnobserve = unobserve
        ModelStore.roots[slowType] = nil
        super.tearDown()
    }

    func testTheLastStopOfObservingDropsTheValue() {
        let block = UnsafeMutableRawPointer.allocate(byteCount: 8, alignment: 16)
        defer { block.deallocate() }
        block.storeBytes(of: Int64(7), as: Int64.self)
        let root = ModelRoot<Int64>(slowType, 8) { $0.load(as: Int64.self) }
        var left: Int32 = 2
        modelChunk = { _, _ in UnsafeRawPointer(block) }
        modelPassEnd = { _ in }
        modelUnobserve = { _, _ in
            left -= 1
            return left
        }
        let read = chat_model_read(type: UInt32(slowType), chunk: 0, off: 0, size: 8, zone: 0)
        _ = [read].withUnsafeBufferPointer { ModelStore.read(0, $0.baseAddress, $0.count) }
        XCTAssertEqual(root.value, 7)
        ModelStore.unobserve(slowType)
        XCTAssertEqual(root.value, 7)
        ModelStore.unobserve(slowType)
        XCTAssertNil(root.value)
    }

    func testPassStopsDecodingAtItsBudgetAndEndsItsReads() {
        let block = UnsafeMutableRawPointer.allocate(byteCount: 8, alignment: 16)
        defer { block.deallocate() }
        block.storeBytes(of: Int64(7), as: Int64.self)
        let slow = ModelRoot<Int64>(slowType, 8) { p in
            Thread.sleep(forTimeInterval: Double(ModelStore.passBudgetNs) / 1e9 + 0.001)
            return p.load(as: Int64.self)
        }
        var ended: [Int32] = []
        modelChunk = { _, _ in UnsafeRawPointer(block) }
        modelPassEnd = { ended.append($0) }
        let read = chat_model_read(type: UInt32(slowType), chunk: 0, off: 0, size: 8, zone: 0)
        let again = [read, read].withUnsafeBufferPointer { ModelStore.read(0, $0.baseAddress, $0.count) }
        XCTAssertTrue(again)
        XCTAssertEqual(ended, [1])
        XCTAssertEqual(slow.value, 7)
    }

    func testPassEndsTheReadsItDecodedAndALaterPassDecodesTheRest() {
        let block = UnsafeMutableRawPointer.allocate(byteCount: 16, alignment: 16)
        defer { block.deallocate() }
        block.storeBytes(of: Int64(7), as: Int64.self)
        block.storeBytes(of: Int64(8), toByteOffset: 8, as: Int64.self)
        var decoded: [Int64] = []
        let root = ModelRoot<Int64>(slowType, 8) { p in
            let v = p.load(as: Int64.self)
            decoded.append(v)
            return v
        }
        var ended: [Int32] = []
        modelChunk = { _, _ in UnsafeRawPointer(block) }
        modelPassEnd = { ended.append($0) }
        var reads = [
            chat_model_read(type: UInt32(slowType), chunk: 0, off: 0, size: 8, zone: 0),
            chat_model_read(type: UInt32(slowType), chunk: 0, off: 8, size: 8, zone: 0)
        ]
        for _ in 0..<2 where !reads.isEmpty {
            let before = decoded.count
            let again = reads.withUnsafeBufferPointer { ModelStore.read(0, $0.baseAddress, $0.count) }
            XCTAssertEqual(ended.last, Int32(decoded.count - before))
            reads.removeFirst(decoded.count - before)
            XCTAssertEqual(again, !reads.isEmpty)
        }
        XCTAssertEqual(decoded, [7, 8])
        XCTAssertEqual(ended.reduce(0, +), 2)
        XCTAssertEqual(root.value, 8)
    }
}
