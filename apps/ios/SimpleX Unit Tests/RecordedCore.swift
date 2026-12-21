import XCTest
@testable import SimpleX
@testable import SimpleXChat

final class RecordedCore {
    private let sendCmd = sendSimpleXCmdStr
    private let parseMarkdown = parseSimpleXMarkdownText
    private let parseUri = parseSanitizeUri
    private let parseServer = parseServerAddress
    private let validName = mkValidName
    private let jsonLength = chatJsonLength
    private let lock = NSLock()
    private var unrecorded: [String] = []
    private(set) var commands: [String: Any] = [:]

    func replay(_ fixture: String, recordedKey: @escaping (String) -> String = { $0 }, unanswered: Set<String> = []) throws {
        let responses = try XCTUnwrap(try fixtureJSON(fixture) as? [String: [String: Any]])
        let commands = responses["commands"] ?? [:]
        let markdown = responses["markdown"] ?? [:]
        let uris = responses["uris"] ?? [:]
        let servers = responses["servers"] ?? [:]
        let names = responses["names"] ?? [:]
        let jsonLengths = responses["jsonLengths"] ?? [:]
        self.commands = commands
        sendSimpleXCmdStr = { [unowned self] cmd, _, _ in
            guard !unanswered.contains(cmd), let response = commands[recordedKey(cmd)] else { self.unrecordedRequest(cmd); return nil }
            return try? JSONSerialization.data(withJSONObject: singleFieldJSON(response))
        }
        parseSimpleXMarkdownText = { [unowned self] str in
            guard let parsed = markdown[str] else { self.unrecordedRequest("markdown \(str)"); return nil }
            return try? jsonDecoder.decode(ParsedMarkdown.self, from: JSONSerialization.data(withJSONObject: singleFieldJSON(parsed)))
        }
        parseSanitizeUri = { [unowned self] str, safe in
            guard !safe, let parsed = uris[str] else { self.unrecordedRequest("uri \(str)"); return nil }
            return try? jsonDecoder.decode(ParsedUri.self, from: JSONSerialization.data(withJSONObject: singleFieldJSON(parsed)))
        }
        parseServerAddress = { [unowned self] str in
            guard let parsed = servers[str] else { self.unrecordedRequest("server \(str)"); return nil }
            return (try? jsonDecoder.decode(ParsedServerAddress.self, from: JSONSerialization.data(withJSONObject: singleFieldJSON(parsed))))?.serverAddress
        }
        mkValidName = { [unowned self] name in
            guard let valid = names[name] as? String else { self.unrecordedRequest("name \(name)"); return name }
            return valid
        }
        chatJsonLength = { [unowned self] str in
            guard let length = jsonLengths[str] as? Int else { self.unrecordedRequest("json length \(str)"); return 0 }
            return length
        }
    }

    func restore() {
        sendSimpleXCmdStr = sendCmd
        parseSimpleXMarkdownText = parseMarkdown
        parseSanitizeUri = parseUri
        parseServerAddress = parseServer
        mkValidName = validName
        chatJsonLength = jsonLength
    }

    func requests() -> [String] {
        locked { unrecorded }
    }

    func clearRequests() {
        locked { unrecorded.removeAll() }
    }

    private func unrecordedRequest(_ request: String) {
        locked { unrecorded.append(request) }
    }

    private func locked<T>(_ f: () -> T) -> T {
        lock.lock()
        defer { lock.unlock() }
        return f()
    }
}

func fixtureJSON(_ fixture: String) throws -> Any {
    let url = URL(fileURLWithPath: #filePath).deletingLastPathComponent().appendingPathComponent("../../../tests/fixtures/api/\(fixture).json")
    return try JSONSerialization.jsonObject(with: Data(contentsOf: url))
}

func singleFieldJSON(_ value: Any) -> Any {
    if let object = value as? [String: Any] {
        var fields = jsonFields(object)
        guard let tag = object["type"] as? String, !msgContentTypes.contains(tag) else { return fields }
        fields["type"] = nil
        return ["_owsf": true, tag: fields]
    } else if let array = value as? [Any] {
        return array.map(singleFieldJSON)
    } else {
        return value
    }
}

private let msgContentTypes: Set<String> = ["text", "link", "image", "video", "voice", "file", "report", "chat"]

private let taggedObjectKeys: Set = ["msgContent", "chatLink"]

private func jsonFields(_ object: [String: Any]) -> [String: Any] {
    object.reduce(into: [:]) { fields, field in
        if taggedObjectKeys.contains(field.key), let tagged = field.value as? [String: Any] {
            fields[field.key] = jsonFields(tagged)
        } else {
            fields[field.key] = singleFieldJSON(field.value)
        }
    }
}
