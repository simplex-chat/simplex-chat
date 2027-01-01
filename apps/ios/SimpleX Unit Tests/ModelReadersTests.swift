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
    private let slowType = 1

    override func tearDown() {
        modelChunk = chunk
        modelPassEnd = passEnd
        ModelStore.roots[slowType] = nil
        super.tearDown()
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

    func testPassEndsEveryDecodedRead() {
        let slow = ModelRoot<Int64>(slowType, 8) { p in p.load(as: Int64.self) }
        var ended: [Int32] = []
        modelPassEnd = { ended.append($0) }
        let absent = chat_model_read(type: UInt32(slowType), chunk: 0, off: 0, size: 0, zone: 0)
        let again = [absent, absent].withUnsafeBufferPointer { ModelStore.read(0, $0.baseAddress, $0.count) }
        XCTAssertFalse(again)
        XCTAssertEqual(ended, [2])
        XCTAssertNil(slow.value)
    }
}
