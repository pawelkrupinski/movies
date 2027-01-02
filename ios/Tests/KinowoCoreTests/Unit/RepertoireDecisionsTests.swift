import XCTest
import KinowoTestSupport
@testable import KinowoCore

/// The rest of the repertoire store's decisions that read nothing: the poster purge, the warm start and
/// the cinema catalog's reply.
final class RepertoireDecisionsTests: XCTestCase {

    private let poster = URL(string: "https://img.test/a.jpg")!
    private let fallback = URL(string: "https://img.test/b.jpg")!

    private func film(_ title: String, poster: URL?, fallbacks: [URL] = []) -> Film {
        Film(title: title, posterURL: poster, fallbackPosterURLs: fallbacks, runtimeMinutes: nil, releaseYear: nil,
             genres: [], ageRating: nil, ratings: .empty, countries: [], directors: [], cast: [], showings: [])
    }

    func testThePurgeKeepsEveryPosterAndFallbackOfTheListing() {
        let films = [film("A", poster: poster, fallbacks: [fallback]), film("B", poster: nil, fallbacks: [fallback])]
        XCTAssertEqual(PosterPurge.keepURLs(films: films, lastPurgeDay: "2026-12-18", today: "2026-12-19"), [poster, fallback, fallback])
    }

    func testThereIsNoPurgeOfAnEmptyListingNorTwiceADay() {
        XCTAssertNil(PosterPurge.keepURLs(films: [], lastPurgeDay: nil, today: "2026-12-19"), "a failed cold load must not wipe the cache")
        XCTAssertNil(PosterPurge.keepURLs(films: [film("A", poster: poster)], lastPurgeDay: "2026-12-19", today: "2026-12-19"))
        XCTAssertNotNil(PosterPurge.keepURLs(films: [film("A", poster: poster)], lastPurgeDay: nil, today: "2026-12-19"))
    }

    func testTheCinemaCatalogIsKeptOnlyFromACurrentDecodable2xx() throws {
        let base = URL(string: "https://kinowo.net")!
        let sent = CinemaCatalog.url(base: base, slug: "warszawa")
        let body = Data(#"{"cinemas":["A","B"],"areas":[]}"#.utf8)
        let ok = httpAnswer(200)
        let missing = httpAnswer(404)
        XCTAssertEqual(try CinemaCatalog.reply(.success((body, ok)), sentURL: sent, currentURL: sent)?.cinemas, ["A", "B"])
        XCTAssertNil(try CinemaCatalog.reply(.success((body, ok)), sentURL: sent, currentURL: CinemaCatalog.url(base: base, slug: "krakow")),
                     "the city changed while it was in flight")
        XCTAssertNil(try CinemaCatalog.reply(.success((body, missing)), sentURL: sent, currentURL: sent))
        XCTAssertThrowsError(try CinemaCatalog.reply(.success((Data("x".utf8), ok)), sentURL: sent, currentURL: sent))
        XCTAssertNil(try CinemaCatalog.reply(.failure(URLError(.timedOut)), sentURL: sent, currentURL: sent))
        XCTAssertEqual(CinemaCatalog.request(url: sent).value(forHTTPHeaderField: "User-Agent"), KinowoUserAgent.value)
        XCTAssertEqual(sent.path, "/warszawa/api/cinemas")
    }
}
