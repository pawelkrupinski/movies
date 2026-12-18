import XCTest
@testable import KinowoCore

/// Format, clock and combined-axis cases of `filteredFor`; the filter and sort axes themselves are
/// `film-listing.json`'s, read by `FilmListingTests`.
final class FilteredForTests: XCTestCase {

    private func slot(_ time: String, _ format: String = "2D NAP") -> Showtime {
        Showtime(time: time, format: format, room: nil, bookingURL: nil)
    }

    private func cinema(_ name: String, _ times: [Showtime]) -> CinemaShowings {
        CinemaShowings(cinema: name, cinemaURL: nil, showtimes: times)
    }

    private func day(_ date: String, _ cinemas: [CinemaShowings]) -> DayShowings {
        DayShowings(date: date, label: date, cinemas: cinemas)
    }

    private func film(
        _ title: String, _ days: [DayShowings],
        countries: [String] = [], genres: [String] = [], directors: [String] = [], cast: [String] = []
    ) -> Film {
        Film(title: title, posterURL: nil, fallbackPosterURLs: [],
             runtimeMinutes: 100, releaseYear: nil, genres: genres, ratings: .empty, countries: countries,
             directors: directors, cast: cast, showings: days)
    }

    // Pinned, never read off the wall clock: XCTest builds every test instance before the
    // first test runs, so a day read from `Date()` here is stale once a run crosses Warsaw
    // midnight, while `filteredFor`'s default `now` has moved on (iOS #500).
    private let now: Date = {
        var cal = Calendar(identifier: .gregorian)
        cal.timeZone = .warsaw
        return cal.date(from: DateComponents(year: 2020, month: 6, day: 15, hour: 12))!
    }()
    private let today = "2020-06-15"
    private let tomorrow = "2020-06-16"

    private func fixture() -> [Film] {
        let mandalorian = film("Mandalorian and Grogu", [
            day(today, [
                cinema("Helonki", [slot("17:00"), slot("20:00", "3D NAP")]),
                cinema("Apollo",  [slot("19:30")]),
            ]),
            day(tomorrow, [
                cinema("Muza", [slot("16:00")]),
            ]),
        ])
        let title2 = film("Title2", [
            day(today, [
                cinema("Apollo", [slot("18:00")]),
            ]),
        ])
        let title3 = film("Title3", [
            day(tomorrow, [
                cinema("Helonki", [slot("21:00")]),
            ]),
        ])
        return [mandalorian, title2, title3]
    }


    func testDisabledCinemasAndFormatIntersect() {
        var f = FormatFilter(); f.dimension = "3D"
        // Only Helonki has a 3D slot — disabling Helonki plus a 3D filter
        // leaves nothing.
        let result = fixture().filteredFor(
            date: .anytime, format: f, query: "",
            hidden: [], disabledCinemas: ["Helonki"], now: now
        )
        XCTAssertTrue(result.isEmpty)
    }

    func testFormatNarrowsShowtimesButKeepsFilmIfAnySlotRemains() {
        var f = FormatFilter()
        f.dimension = "3D"
        let result = fixture().filteredFor(
            date: .anytime, format: f, query: "",
            hidden: [], now: now
        )
        XCTAssertEqual(result.map(\.title), ["Mandalorian and Grogu"])
        let mando = result[0]
        let todayDay = mando.showings.first { $0.date == today }!
        XCTAssertEqual(todayDay.cinemas.count, 1)
        XCTAssertEqual(todayDay.cinemas[0].cinema, "Helonki")
        XCTAssertEqual(todayDay.cinemas[0].showtimes.map(\.time), ["20:00"])
    }

    func testCombinedFiltersIntersect() {
        let result = fixture().filteredFor(
            date: .today, format: .empty, query: "Mand",
            hidden: ["Title2"], disabledCinemas: ["Apollo", "Muza"], now: now
        )
        XCTAssertEqual(result.map(\.title), ["Mandalorian and Grogu"])
        let todayDay = result[0].showings[0]
        XCTAssertEqual(todayDay.cinemas.map(\.cinema), ["Helonki"])
    }

    func testTodayFilterUsesProvidedNowNotSystemClock() {
        let films = [
            film("A", [day(today, [cinema("X", [slot("18:00")])])]),
            film("B", [day(tomorrow, [cinema("X", [slot("19:00")])])]),
        ]

        let filtered = films.filteredFor(
            date: .today, format: .empty, query: "",
            hidden: [],
            now: now
        )
        XCTAssertEqual(filtered.map(\.title), ["A"])
        XCTAssertEqual(filtered[0].showings.map(\.date), [today])
    }





}
