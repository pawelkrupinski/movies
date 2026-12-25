import XCTest
@testable import KinowoCore
import KinowoTestSupport

/// `[Film].groupedByCinema()`, held to `test/resources/cinema-grouping.json`, which Android's
/// GroupedByCinemaTest reads too (the web renders no whole-listing by-cinema view).
final class GroupedByCinemaTests: XCTestCase, ListingFixtures {

    private struct Row: Decodable, Equatable { let date: String; let cinema: String; let times: [String] }
    private struct Entry: Decodable, Equatable { let title: String; let showings: [Row] }
    private struct Section: Decodable, Equatable { let cinema: String; let films: [Entry] }
    private struct Vectors: Decodable {
        struct Case: Decodable { let name: String; let films: [Entry]; let expect: [Section] }
        let cases: [Case]
    }

    private func film(_ entry: Entry) -> Film {
        film(entry.title, days(entry.showings.map { ($0.date, $0.cinema, $0.times) }))
    }

    private func entry(_ film: Film) -> Entry {
        Entry(title: film.title, showings: film.showings.flatMap { day in
            day.cinemas.map { Row(date: day.date, cinema: $0.cinema, times: $0.showtimes.map(\.time)) }
        })
    }

    func testEveryCaseOfTheSharedVectors() throws {
        let v = try SharedVectors.load("cinema-grouping.json", as: Vectors.self)
        XCTAssertFalse(v.cases.isEmpty)
        for c in v.cases {
            let sections = c.films.map(film).groupedByCinema().map { Section(cinema: $0.cinema, films: $0.films.map(entry)) }
            XCTAssertEqual(sections, c.expect, c.name)
        }
    }
}
