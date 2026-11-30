import XCTest
@testable import KinowoCore

/// `[Film].sorted(by:)` for films with nothing to rank on. The weighted rating and every ordered case
/// are `film-listing.json`'s, read by `FilmListingTests`.
final class SortOptionTests: XCTestCase {

    private func ratings(imdb: Double? = nil, metascore: Int? = nil,
                         rt: Int? = nil, filmweb: Double? = nil) -> Film.Ratings {
        Film.Ratings(
            imdb: imdb, imdbURL: nil,
            metascore: metascore, metacriticURL: nil,
            rottenTomatoes: rt, rottenTomatoesURL: nil,
            filmweb: filmweb, filmwebURL: nil
        )
    }

    private func film(_ title: String, _ r: Film.Ratings = .empty,
                      showings: [DayShowings] = []) -> Film {
        Film(title: title, posterURL: nil, fallbackPosterURLs: [],
             runtimeMinutes: nil, releaseYear: nil, genres: [], ratings: r,
             countries: [], directors: [], cast: [], showings: showings)
    }

    func testEarliestSortIsStableForFilmsWithNoShowings() {
        // Nothing to rank on — both carry the same sentinel key, so the input
        // order survives (Swift's `sorted` is not itself stable).
        let films = [
            film("First", ratings(imdb: 1.0)),
            film("Second", ratings(imdb: 9.0)),
        ]
        XCTAssertEqual(films.sorted(by: .earliest).map(\.title), ["First", "Second"])
    }
}
