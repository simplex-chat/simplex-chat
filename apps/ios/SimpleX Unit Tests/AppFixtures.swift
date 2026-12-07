import XCTest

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

@MainActor
func waitFor(_ condition: @escaping () -> Bool) async throws {
    for _ in 0..<600 {
        if condition() { return }
        try await Task.sleep(nanoseconds: 50_000_000)
    }
    throw XCTestError(.timeoutWhileWaiting)
}
