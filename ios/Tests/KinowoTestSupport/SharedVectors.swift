import Foundation

/// A checked-in vector file of `test/resources/`, which Android and the web read too: the platforms
/// hold their display and sync decisions to the same cases (the display-logic-on-all-clients rule).
public enum SharedVectors {
    /// Found from THIS file, which sits at `ios/Tests/KinowoTestSupport/`, four levels below the repo root.
    public static func load<T: Decodable>(_ name: String, as type: T.Type = T.self) throws -> T {
        let root = URL(fileURLWithPath: #filePath)
            .deletingLastPathComponent()   // KinowoTestSupport
            .deletingLastPathComponent()   // Tests
            .deletingLastPathComponent()   // ios
            .deletingLastPathComponent()   // repo root
        let data = try Data(contentsOf: root.appendingPathComponent("test/resources/\(name)"))
        return try JSONDecoder().decode(type, from: data)
    }
}
