import XCTest
@testable import SimpleX
@testable import SimpleXChat

final class PlaybackSpeedTests: XCTestCase {
    func testTapGoesFromNormalToFasterToSlower() {
        XCTAssertEqual([PlaybackSpeed.x1, .x1_4, .x0_7].map(\.next), [.x1_4, .x0_7, .x1])
        XCTAssertEqual([PlaybackSpeed.x0_5, .x0_6, .x0_85, .x1_2, .x1_7, .x2].map(\.next), Array(repeating: .x1, count: 6))
    }

    func testRatesAreQuarterOctaves() {
        for (i, speed) in PlaybackSpeed.allCases.enumerated() {
            XCTAssertEqual(speed.rate, pow(2, Float(i - 4) / 4), accuracy: 1e-6)
        }
    }

    func testMenusListFiveThenNineSpeeds() {
        XCTAssertEqual(PlaybackSpeed.main.map(\.text), ["0.5×", "0.7×", "1×", "1.4×", "2×"])
        XCTAssertEqual(PlaybackSpeed.allCases.map(\.text), ["0.5×", "0.6×", "0.7×", "0.85×", "1×", "1.2×", "1.4×", "1.7×", "2×"])
    }

    func testPlayerStartsAndChangesAtTheChosenRate() throws {
        let name = "playback-speed-test.wav"
        try FileManager.default.createDirectory(at: getAppFilesDirectory(), withIntermediateDirectories: true)
        try silentWav().write(to: getAppFilePath(name))
        defer { try? FileManager.default.removeItem(at: getAppFilePath(name)) }
        let player = AudioPlayer(onTimer: { _ in }, onFinishPlayback: {})
        defer { player.stop() }
        player.start(fileSource: CryptoFile.plain(name), at: nil, speed: .x2)
        let avPlayer = try XCTUnwrap(player.audioPlayer)
        XCTAssertTrue(avPlayer.enableRate)
        XCTAssertEqual(avPlayer.rate, 2)
        player.setSpeed(.x0_7)
        XCTAssertEqual(avPlayer.rate, PlaybackSpeed.x0_7.rate)
    }
}

private func silentWav(sampleRate: Int = 8000) -> Data {
    let samples = Data(count: sampleRate * 2)
    var wav = Data()
    func append<T: FixedWidthInteger>(_ value: T) {
        withUnsafeBytes(of: value.littleEndian) { wav.append(contentsOf: $0) }
    }
    wav.append(contentsOf: "RIFF".utf8)
    append(UInt32(36 + samples.count))
    wav.append(contentsOf: "WAVEfmt ".utf8)
    append(UInt32(16))
    append(UInt16(1))
    append(UInt16(1))
    append(UInt32(sampleRate))
    append(UInt32(sampleRate * 2))
    append(UInt16(2))
    append(UInt16(16))
    wav.append(contentsOf: "data".utf8)
    append(UInt32(samples.count))
    return wav + samples
}
