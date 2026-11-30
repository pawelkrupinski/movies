import Foundation

/// A checked-in vector file of `test/resources/`, which Android and the web read too: the platforms
/// hold their display logic to the same cases (the display-logic-on-all-clients rule).
enum SharedVectors {
    static func load<T: Decodable>(_ name: String, as type: T.Type = T.self, filePath: String = #filePath) throws -> T {
        let root = URL(fileURLWithPath: filePath)
            .deletingLastPathComponent()   // Support
            .deletingLastPathComponent()   // KinowoCoreTests
            .deletingLastPathComponent()   // Tests
            .deletingLastPathComponent()   // ios
            .deletingLastPathComponent()   // repo root
        let data = try Data(contentsOf: root.appendingPathComponent("test/resources/\(name)"))
        return try JSONDecoder().decode(type, from: data)
    }
}
