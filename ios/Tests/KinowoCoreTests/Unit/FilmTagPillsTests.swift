import XCTest
@testable import KinowoCore
import KinowoTestSupport

/// `FilmTagPills` held to `test/resources/format-tag-pills.json`, the vectors the
/// web's FilmTagPillsSpec and PageJsBehaviourSpec and Android's FilmTagPillsTest
/// read too: the three clients offer the same pill rows and show the same slots.
final class FilmTagPillsTests: XCTestCase {

    private struct Vectors: Decodable {
        struct Row: Decodable { let kind: String; let tokens: [String] }
        struct Selection: Decodable { let selected: [String]; let visible: [Bool] }
        struct Case: Decodable {
            let name: String; let country: String?; let formats: [String]; let rows: [Row]; let selections: [Selection]
        }
        let dimensionTokens: Set<String>
        let impliedVersions: [String: String]
        let screenTokens: Set<String>
        let accessTokens: Set<String>
        let kindOrder: [String]
        let cases: [Case]
    }

    private func vectors() throws -> Vectors {
        try SharedVectors.load("format-tag-pills.json", as: Vectors.self)
    }

    func testTheKindsAreTheSharedVectorsOnes() throws {
        let v = try vectors()
        XCTAssertEqual(FormatTokenFilter.dimensionTokens, v.dimensionTokens)
        XCTAssertEqual(FilmTagPills.screenTokens, v.screenTokens)
        XCTAssertEqual(FilmTagPills.accessTokens, v.accessTokens)
        XCTAssertEqual(FilmTagPills.Kind.allCases.map(\.rawValue), v.kindOrder)
        XCTAssertEqual(FilmTagPills.impliedVersions, v.impliedVersions)
    }

    func testEveryCaseOffersTheSharedVectorsRows() throws {
        let v = try vectors()
        XCTAssertFalse(v.cases.isEmpty)
        for c in v.cases {
            let rows = FilmTagPills.rows(formats: c.formats, impliedVersion: c.country.flatMap { v.impliedVersions[$0] })
            XCTAssertEqual(rows.map(\.kind.rawValue), c.rows.map(\.kind), c.name)
            XCTAssertEqual(rows.map(\.tokens), c.rows.map(\.tokens), c.name)
        }
    }

    func testEveryCaseShowsTheSharedVectorsSlots() throws {
        let v = try vectors()
        for c in v.cases {
            let implied = c.country.flatMap { v.impliedVersions[$0] }
            for s in c.selections {
                XCTAssertEqual(c.formats.map { FilmTagPills.shows($0, selected: Set(s.selected), impliedVersion: implied) },
                               s.visible,
                               "\(c.name), \(s.selected)")
            }
        }
    }

    func testFilteringDropsACinemaAndADayLeftWithNoSlot() {
        let slot = { (format: String) in Showtime(time: "12:00", format: format, room: nil, bookingURL: nil) }
        let days = [
            DayShowings(date: "2026-12-22", label: "", cinemas: [
                CinemaShowings(cinema: "A", cinemaURL: nil, showtimes: [slot("2D DUB"), slot("3D NAP")]),
                CinemaShowings(cinema: "B", cinemaURL: nil, showtimes: [slot("2D NAP")]),
            ]),
            DayShowings(date: "2026-12-23", label: "", cinemas: [
                CinemaShowings(cinema: "A", cinemaURL: nil, showtimes: [slot("2D NAP")]),
            ]),
        ]
        let kept = FilmTagPills.filtered(days, selected: ["3D"], impliedVersion: "NAP")
        XCTAssertEqual(kept.map(\.date), ["2026-12-22"])
        XCTAssertEqual(kept.first?.cinemas.map(\.cinema), ["A"])
        XCTAssertEqual(kept.first?.cinemas.first?.showtimes.map(\.format), ["3D NAP"])
        XCTAssertEqual(FilmTagPills.filtered(days, selected: [], impliedVersion: "NAP"), days)
    }
}
