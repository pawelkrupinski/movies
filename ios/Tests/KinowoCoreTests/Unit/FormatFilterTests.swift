import XCTest
@testable import KinowoCore

final class FormatFilterTests: XCTestCase {

    private func slot(_ time: String, _ format: String) -> Showtime {
        Showtime(time: time, format: format, room: nil, bookingURL: nil)
    }

    func testEmptyFilterMatchesEverything() {
        let f = FormatFilter()
        XCTAssertTrue(f.isEmpty)
        XCTAssertTrue(f.matches(showtime: slot("10:00", "2D NAP"), impliedVersion: nil))
        XCTAssertTrue(f.matches(showtime: slot("23:59", "3D DUB IMAX"), impliedVersion: nil))
        XCTAssertTrue(f.matches(showtime: slot("abc", ""), impliedVersion: nil))
    }

    func testDimensionConstraint() {
        var f = FormatFilter()
        f.dimension = "3D"
        XCTAssertFalse(f.isEmpty)
        XCTAssertTrue(f.matches(showtime: slot("18:00", "3D NAP"), impliedVersion: nil))
        XCTAssertFalse(f.matches(showtime: slot("18:00", "2D NAP"), impliedVersion: nil))
    }

    func testLanguageConstraint() {
        var f = FormatFilter()
        f.language = "NAP"
        XCTAssertTrue(f.matches(showtime: slot("18:00", "2D NAP"), impliedVersion: nil))
        XCTAssertFalse(f.matches(showtime: slot("18:00", "2D DUB"), impliedVersion: nil))
    }

    func testLanguageConstraintOnAnotherCountrysToken() {
        // The picker now offers the selected country's own pair, so a German
        // user's "subtitles" is `OmU` — and it must match German showtimes, not
        // Poland's `NAP` which no German screening carries.
        var f = FormatFilter()
        f.language = "OmU"
        XCTAssertTrue(f.matches(showtime: slot("18:00", "2D OmU"), impliedVersion: nil))
        XCTAssertFalse(f.matches(showtime: slot("18:00", "2D DF"), impliedVersion: nil))
        XCTAssertFalse(f.matches(showtime: slot("18:00", "2D NAP"), impliedVersion: nil))
    }

    func testImaxRequiresImaxToken() {
        var f = FormatFilter()
        f.imax = true
        XCTAssertTrue(f.matches(showtime: slot("20:00", "IMAX 3D"), impliedVersion: nil))
        XCTAssertFalse(f.matches(showtime: slot("20:00", "3D NAP"), impliedVersion: nil))
    }

    private func film(_ formatsByDay: [String]...) -> Film {
        Film(title: "Film", posterURL: nil, fallbackPosterURLs: [],
             runtimeMinutes: 90, releaseYear: nil, genres: [], ratings: .empty,
             countries: [], directors: [], cast: [],
             showings: formatsByDay.enumerated().map { i, formats in
                 DayShowings(date: "2026-05-2\(i)", label: "", cinemas: [
                     CinemaShowings(cinema: "Kino", cinemaURL: nil,
                                    showtimes: formats.map { slot("18:00", $0) })
                 ])
             })
    }

    // The Filtry sheet offers "IMAX only" just where a showtime on ANY loaded
    // day carries the token — elsewhere it could only blank the list.
    func testHasImaxShowtimeLooksAtEveryDay() {
        XCTAssertFalse([Film]().hasImaxShowtime)
        XCTAssertFalse([film(["2D NAP"], ["3D DUB"])].hasImaxShowtime)
        XCTAssertTrue([film(["2D NAP"]), film(["2D"], ["IMAX 3D"])].hasImaxShowtime)
    }

    // An IMAX pick carried into a city without IMAX (city switch, deep link)
    // is dropped rather than blanking a list whose sheet has no toggle to undo it.
    func testApplicableDropsImaxWhereNoShowtimeHasIt() {
        var f = FormatFilter()
        f.imax = true
        f.dimension = "3D"
        let without = f.applicable(to: [film(["3D NAP"])])
        XCTAssertFalse(without.imax)
        XCTAssertEqual(without.dimension, "3D")
        XCTAssertEqual(f.applicable(to: [film(["IMAX 3D"])]), f)
    }

    func testFromHourMinuteBoundary() {
        var f = FormatFilter()
        f.fromHour = 18
        f.fromMinute = 30
        XCTAssertEqual(f.fromMinutes, 18 * 60 + 30)
        XCTAssertTrue(f.matches(showtime: slot("18:30", "2D NAP"), impliedVersion: nil))
        XCTAssertFalse(f.matches(showtime: slot("18:29", "2D NAP"), impliedVersion: nil))
        XCTAssertTrue(f.matches(showtime: slot("19:00", "2D NAP"), impliedVersion: nil))
        // Unparseable time is kept — mirrors the web's `timeMin < 0` guard.
        XCTAssertTrue(f.matches(showtime: slot("abc", "2D NAP"), impliedVersion: nil))
    }

    func testFromHourDowolnaIsNoConstraint() {
        var f = FormatFilter()
        f.fromHour = -1
        f.fromMinute = 30
        XCTAssertNil(f.fromMinutes)
        XCTAssertTrue(f.isEmpty)
        XCTAssertTrue(f.matches(showtime: slot("00:00", "2D NAP"), impliedVersion: nil))
    }

    func testMultipleConstraintsCombine() {
        var f = FormatFilter()
        f.dimension = "3D"
        f.language = "NAP"
        f.fromHour = 18
        f.fromMinute = 30
        XCTAssertTrue(f.matches(showtime: slot("19:00", "3D NAP"), impliedVersion: nil))
        XCTAssertFalse(f.matches(showtime: slot("18:00", "3D NAP"), impliedVersion: nil))
        XCTAssertFalse(f.matches(showtime: slot("19:00", "2D NAP"), impliedVersion: nil))
        XCTAssertFalse(f.matches(showtime: slot("19:00", "3D DUB"), impliedVersion: nil))
        XCTAssertTrue(f.matches(showtime: slot("18:30", "3D NAP IMAX"), impliedVersion: nil))
    }

    // MARK: – no tag means 2D, and in Poland NAP (the owner, 2026-12-22: Multikino tags only its dubbed slots)

    func testASlotNamingNoVersionIsTheCountrysImpliedOne() {
        let nap = FormatFilter(language: "NAP")
        XCTAssertTrue(nap.matches(showtime: slot("18:00", "2D"), impliedVersion: "NAP"))
        XCTAssertFalse(nap.matches(showtime: slot("18:00", "2D"), impliedVersion: nil))
        XCTAssertFalse(FormatFilter(language: "DUB").matches(showtime: slot("18:00", "2D"), impliedVersion: "NAP"))
        // A slot naming a version of its own is never also the implied one.
        XCTAssertFalse(nap.matches(showtime: slot("18:00", "2D LEK"), impliedVersion: "NAP"))
    }

    func testASlotNamingNoDimensionIs2D() {
        XCTAssertTrue(FormatFilter(dimension: "2D").matches(showtime: slot("18:00", "NAP"), impliedVersion: "NAP"))
        XCTAssertFalse(FormatFilter(dimension: "3D").matches(showtime: slot("18:00", "NAP"), impliedVersion: "NAP"))
    }
}
