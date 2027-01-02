import XCTest
@testable import KinowoCore
import KinowoTestSupport

/// Regression for the day header staying in the DEPLOYMENT's default
/// language after a visitor picks a different in-app language
/// (`LanguageSelection`, independent of the deployment/country) — the
/// server's `DayShowings.label` is baked once and never reflects that pick,
/// so `ShowingsView` derives the label from `DateLabel.format` instead.
/// Mirrors `DateFormatter.scala`'s output byte-for-byte for the languages
/// this app ships.
final class DateLabelTests: XCTestCase {

    // Language by language, weekday, month and the year suffix:
    // `test/resources/date-label.json`, which Android's DateLabelTest, the server's DateFormatterSpec
    // and the web page's `formatDateLabel` read too.

    private struct Vectors: Decodable {
        struct Case: Decodable { let date: String; let labels: [String: String] }
        let currentYear: Int
        let cases: [Case]
    }

    func testEveryCaseOfTheSharedVectors() throws {
        let v = try SharedVectors.load("date-label.json", as: Vectors.self)
        XCTAssertFalse(v.cases.isEmpty)
        for c in v.cases {
            for (language, label) in c.labels {
                XCTAssertEqual(
                    DateLabel.format(isoDate: c.date, locale: Locale(identifier: language), currentYear: v.currentYear),
                    label, "\(c.date) in \(language)")
            }
        }
    }

    /// The doc promises an unparseable date comes back as-is. `Calendar`
    /// silently rolls an out-of-range month/day over instead of failing, so
    /// month 13 used to index past the month tables and trap.
    func testOutOfRangeDateComesBackUnchangedInsteadOfCrashing() {
        XCTAssertEqual(DateLabel.format(isoDate: "2026-13-04", locale: Locale(identifier: "pl"), currentYear: 2026), "2026-13-04")
        XCTAssertEqual(DateLabel.format(isoDate: "2026-13-04", locale: Locale(identifier: "en"), currentYear: 2026), "2026-13-04")
        XCTAssertEqual(DateLabel.format(isoDate: "2026-02-30", locale: Locale(identifier: "en"), currentYear: 2026), "2026-02-30")
    }

    /// `format` reads the year in UTC, so the caller's instant is turned into one the same way.
    func testTheYearOfAnInstantIsItsUTCCalendarYear() {
        XCTAssertEqual(DateLabel.year(of: Date(timeIntervalSince1970: 1_798_761_599)), 2026)
        XCTAssertEqual(DateLabel.year(of: Date(timeIntervalSince1970: 1_798_761_600)), 2027)
    }
}
