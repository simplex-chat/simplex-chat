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
