import XCTest
@testable import KinowoCore
import KinowoTestSupport

/// The listing's filter and sort (`filteredFor`, `sorted`, mirroring the web's `applyFilters` and
/// `compareCards`), held to `test/resources/film-listing.json`, which Android's FilmListingTest and
/// the web's page and server specs read too: every case through the pipeline as the view model runs
/// it, `filteredFor(...).sorted(by:)`.
final class FilmListingTests: XCTestCase, ListingFixtures {

    private struct Vectors: Decodable {
        struct Row: Decodable { let date: String; let cinema: String; let times: [String] }
        struct Entry: Decodable {
            let title: String
            let showings: [Row]
            let ratings: Film.Ratings?
            let weighted: Double?
            let countries: [String]?
            let genres: [String]?
            let directors: [String]?
            let cast: [String]?
            let searchTitles: [String]?
        }
        struct Setting: Decodable {
            let date: String?
            let fromHour: Int?
            let query: String?
            let hidden: [String]?
            let disabledCinemas: [String]?
            let excludedCountries: [String]?
            let excludedGenres: [String]?
            let excludedDirectors: [String]?
            let excludedCast: [String]?
            let sort: String?
        }
        struct Expected: Decodable { let title: String; let slots: [String]? }
        struct Case: Decodable {
            let name: String
            let filter: Setting
            let films: [Entry]
            let expect: [Expected]
        }
        let now: String
        let zone: String
        let cases: [Case]
    }

    private let vectors = Result { try SharedVectors.load("film-listing.json", as: Vectors.self) }

    private func film(_ entry: Vectors.Entry) -> Film {
        var film = Film(title: entry.title, posterURL: nil, fallbackPosterURLs: [],
                        runtimeMinutes: 100, releaseYear: nil, genres: entry.genres ?? [],
                        ratings: entry.ratings ?? .empty, countries: entry.countries ?? [],
                        directors: entry.directors ?? [], cast: entry.cast ?? [],
                        showings: days(entry.showings.map { ($0.date, $0.cinema, $0.times) }))
        film.searchTitles = entry.searchTitles
        return film
    }

    private func dateFilter(_ name: String?) -> DateFilter {
        switch name ?? "anytime" {
        case "anytime": return .anytime
        case "today": return .today
        case "tomorrow": return .tomorrow
        case "week": return .week
        case let iso: return .specific(iso)
        }
    }

    private func slots(_ film: Film) -> [String] {
        film.showings.flatMap { day in
            day.cinemas.flatMap { c in c.showtimes.map { "\(day.date)|\(c.cinema)|\($0.time)" } }
        }
    }

    func testEveryCaseOfTheSharedVectors() throws {
        let v = try vectors.get()
        XCTAssertFalse(v.cases.isEmpty)
        let now = ISO8601DateFormatter().date(from: v.now)!
        let zone = TimeZone(identifier: v.zone)!
        for c in v.cases {
            let s = c.filter
            let listing = c.films.map(film)
                .filteredFor(
                    ListingPicks(date: dateFilter(s.date), query: s.query ?? "", hidden: Set(s.hidden ?? []),
                                 disabledCinemas: Set(s.disabledCinemas ?? [])),
                    format: FormatFilter(fromHour: s.fromHour ?? -1),
                    excluding: ExcludedAxes(countries: Set(s.excludedCountries ?? []), genres: Set(s.excludedGenres ?? []),
                                            directors: Set(s.excludedDirectors ?? []), cast: Set(s.excludedCast ?? [])),
                    at: ListingMoment(now: now, zone: zone))
                .sorted(by: s.sort == "rating" ? .rating : .earliest)
            XCTAssertEqual(listing.map(\.title), c.expect.map(\.title), c.name)
            for (expected, shown) in zip(c.expect, listing) {
                if let want = expected.slots { XCTAssertEqual(slots(shown), want, "\(c.name): \(expected.title)") }
            }
        }
    }

    func testTheWeightedRatingIsTheMeanOfThePresentScoresOnATenScale() throws {
        let weighted = try vectors.get().cases.flatMap(\.films).filter { $0.weighted != nil }
        XCTAssertFalse(weighted.isEmpty)
        for entry in weighted {
            XCTAssertEqual((entry.ratings ?? .empty).weightedRating, entry.weighted!, accuracy: 1e-9, entry.title)
        }
    }
}
