import XCTest
@testable import KinowoCore
import KinowoTestSupport

/// `[Film].groupedByCinema()`, held to `test/resources/cinema-grouping.json`, which Android's
/// GroupedByCinemaTest reads too (the web renders no whole-listing by-cinema view).
final class GroupedByCinemaTests: XCTestCase {

    private struct Row: Decodable, Equatable { let date: String; let cinema: String; let times: [String] }
    private struct Entry: Decodable, Equatable { let title: String; let showings: [Row] }
    private struct Section: Decodable, Equatable { let cinema: String; let films: [Entry] }
    private struct Vectors: Decodable {
        struct Case: Decodable { let name: String; let films: [Entry]; let expect: [Section] }
        let cases: [Case]
    }

    private func film(_ entry: Entry) -> Film {
        var days: [DayShowings] = []
        for row in entry.showings {
            let showtimes = row.times.map { Showtime(time: $0, format: "2D NAP", room: nil, bookingURL: nil) }
            let group = CinemaShowings(cinema: row.cinema, cinemaURL: nil, showtimes: showtimes)
            if let d = days.firstIndex(where: { $0.date == row.date }) {
                days[d] = DayShowings(date: row.date, label: row.date, cinemas: days[d].cinemas + [group])
            } else {
                days.append(DayShowings(date: row.date, label: row.date, cinemas: [group]))
            }
        }
        return Film(title: entry.title, posterURL: nil, fallbackPosterURLs: [],
                    runtimeMinutes: 100, releaseYear: nil, genres: [], ratings: .empty, countries: [], directors: [], cast: [], showings: days)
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
