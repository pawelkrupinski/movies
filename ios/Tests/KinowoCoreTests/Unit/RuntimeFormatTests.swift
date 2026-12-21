import XCTest
@testable import KinowoCore
import KinowoTestSupport

/// The runtime pill's text (`Film.runtimeText`), held to `test/resources/runtime-format.json`,
/// which Android's RuntimeFormatTest and the web's CardFormatSpec read too.
final class RuntimeFormatTests: XCTestCase {

    private struct Vectors: Decodable {
        struct Case: Decodable { let minutes: Int; let text: String }
        let cases: [Case]
    }

    func testEveryCaseOfTheSharedVectors() throws {
        let v = try SharedVectors.load("runtime-format.json", as: Vectors.self)
        XCTAssertFalse(v.cases.isEmpty)
        for c in v.cases {
            XCTAssertEqual(Film.runtimeText(minutes: c.minutes), c.text, "\(c.minutes) minutes")
        }
    }
}
