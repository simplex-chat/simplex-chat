import XCTest
@testable import SimpleXChat

final class ImageFileTests: XCTestCase {
    func testHeifAndCameraRawAreImageFilesButAvifAndTextAreNot() {
        func isoMedia(_ brand: String) -> Data { Data([0, 0, 0, 0x18]) + Data("ftyp\(brand)".utf8) + Data(count: 12) }
        func padded(_ signature: String) -> Data { Data(signature.utf8) + Data(count: 16) }
        XCTAssertEqual(["heic", "heix", "hevc", "hevx", "heim", "heis", "mif1", "msf1", "crx "].filter { !isImageFile(isoMedia($0)) }, [])
        XCTAssertEqual(["FUJIFILMCCD-RAW 0201", "IIRO", "IIRS", "MMOR", "MMSR", "IIU\0", "MM\0U", "II*\0\u{10}\0\0\0CR\u{2}\0"].filter { !isImageFile(padded($0)) }, [])
        XCTAssertFalse(isImageFile(Data("pasted text".utf8)))
        XCTAssertFalse(isImageFile(isoMedia("avif")))
    }
}
