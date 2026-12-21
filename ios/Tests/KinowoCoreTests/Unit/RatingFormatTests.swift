import XCTest
@testable import KinowoCore
import KinowoTestSupport

/// Locks the IMDb / Filmweb pill score format (`Film.Ratings.scoreText`) to `test/resources/rating-score.json`,
/// which Android's RatingFormatTest and the web's CardFormatSpec read too. The bug it guards: a
/// whole-number score (7.0) must render "7.0", not "7".
final class RatingFormatTests: XCTestCase {

    private struct Vectors: Decodable {
        struct Case: Decodable { let score: Double; let text: String }
        let cases: [Case]
    }

    func testEveryCaseOfTheSharedVectors() throws {
        let v = try SharedVectors.load("rating-score.json", as: Vectors.self)
        XCTAssertFalse(v.cases.isEmpty)
        for c in v.cases {
            XCTAssertEqual(Film.Ratings.scoreText(c.score), c.text, "\(c.score)")
        }
    }
}
