import Foundation
@testable import KinowoCore

/// Listing values built in one line, for the tests that assemble films by hand: a
/// slot, a cinema's slots, a day, a film, and a Warsaw wall-clock date. A test class
/// adopts it to call them as its own.
protocol ListingFixtures {}

extension ListingFixtures {
    /// A wall-clock time in Warsaw, the zone the listings' dates and times are in.
    func warsawDate(year: Int, month: Int, day: Int, hour: Int = 12, minute: Int = 0) -> Date {
        var calendar = Calendar(identifier: .gregorian)
        calendar.timeZone = .warsaw
        return DateComponents(calendar: calendar, timeZone: calendar.timeZone,
                              year: year, month: month, day: day, hour: hour, minute: minute).date!
    }

    func slot(_ time: String, _ format: String = "2D") -> Showtime {
        Showtime(time: time, format: format, room: nil, bookingURL: nil)
    }

    func cinema(_ name: String, _ times: [Showtime]) -> CinemaShowings {
        CinemaShowings(cinema: name, cinemaURL: nil, showtimes: times)
    }

    func day(_ date: String, _ cinemas: [CinemaShowings]) -> DayShowings {
        DayShowings(date: date, label: date, cinemas: cinemas)
    }

    func film(_ title: String, _ days: [DayShowings]) -> Film {
        Film(title: title, posterURL: nil, fallbackPosterURLs: [], runtimeMinutes: 90, releaseYear: nil, genres: [],
             ratings: .empty, countries: [], directors: [], cast: [], showings: days)
    }

    /// The days a film's (date, cinema, times) rows describe, in first-seen order:
    /// one cinema's times on one day gather into one group, every slot "2D NAP".
    func days(_ rows: [(date: String, cinema: String, times: [String])]) -> [DayShowings] {
        var days: [DayShowings] = []
        for row in rows {
            let showtimes = row.times.map { slot($0, "2D NAP") }
            guard let d = days.firstIndex(where: { $0.date == row.date }) else {
                days.append(day(row.date, [cinema(row.cinema, showtimes)]))
                continue
            }
            var cinemas = days[d].cinemas
            if let c = cinemas.firstIndex(where: { $0.cinema == row.cinema }) {
                cinemas[c] = cinema(row.cinema, cinemas[c].showtimes + showtimes)
            } else {
                cinemas.append(cinema(row.cinema, showtimes))
            }
            days[d] = day(row.date, cinemas)
        }
        return days
    }
}
