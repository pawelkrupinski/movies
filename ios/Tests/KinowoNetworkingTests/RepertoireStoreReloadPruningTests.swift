import XCTest
import Observation
import KinowoTestSupport
@testable import KinowoCore
@testable import KinowoNetworking

/// Regression coverage for `RepertoireStore.reload()`: every path that
/// updates `films` must re-prune against the CALLER's own clock, not trust
/// whatever the network handed back as already-current. A foreground
/// transition runs `pruneStaleShowings()` first (see `ContentView`'s
/// `scenePhase` handler); if `reload()` then clobbers `films` with a payload
/// that wasn't re-pruned, a screening more than 30 minutes in the past can
/// ride straight back onto the grid.
@MainActor
final class RepertoireStoreReloadPruningTests: XCTestCase {

    private let deployment = URL(string: "https://reload-pruning-test.invalid")!
    private let city = "testcity"
    /// One instance for the whole case: saves and reads are ordered per cache.
    private let directory = ConditionalPayloadCache<Film>.scratchDirectory()
    private lazy var cache = ConditionalPayloadCache<Film>.repertoire(in: directory)

    override func tearDown() {
        ConditionalPayloadCache<Film>.discardScratchDirectory(directory)
        URLProtocolStub.handler = nil
        super.tearDown()
    }

    // MARK: - A freshly-decoded (200) response

    /// Even though the server is expected to have already dropped past
    /// screenings at request time, a slow round trip (or a response generated
    /// a little earlier than it's applied) can still land one more than 30
    /// minutes stale. `reload()` must not trust that — this is the exact
    /// gap that let a foreground `pruneStaleShowings()` get clobbered by the
    /// `reloadIfStale()` it's immediately followed by.
    func testReloadPrunesAScreeningTheServerSentBackAsPast() async throws {
        let now = Date()
        let (date, time) = warsawDateAndTime(now.addingTimeInterval(-45 * 60))
        let stalePayload = [film(date: date, time: time)]

        URLProtocolStub.handler = { request in
            request.url!.path.hasSuffix("/cinemas")
                ? .init(statusCode: 404, headers: [:], body: Data())
                : jsonResponse(stalePayload)
        }

        let store = RepertoireStore(base: deployment, citySlug: city, session: URLProtocolStub.session(), cache: cache, posters: .throwaway(), clock: FixedClock.reference)
        await store.reload(now: now)

        XCTAssertTrue(store.films.isEmpty,
                       "a screening 45 minutes in the past should have been pruned from a freshly-fetched payload, got \(store.films)")
    }

    /// `@Observable`: the grid, which reads `films`, hears a reload land them.
    func testAReaderOfTheFilmsHearsAReloadLandThem() async throws {
        let now = Date()
        let (date, time) = warsawDateAndTime(now.addingTimeInterval(60 * 60))
        let payload = [film(date: date, time: time)]
        URLProtocolStub.handler = { request in
            request.url!.path.hasSuffix("/cinemas")
                ? .init(statusCode: 404, headers: [:], body: Data())
                : jsonResponse(payload)
        }
        let store = RepertoireStore(base: deployment, citySlug: city, session: URLProtocolStub.session(), cache: cache, posters: .throwaway(), clock: FixedClock.reference)
        let heard = LockedValue(false)
        withObservationTracking { _ = store.films } onChange: { heard.withLock { $0 = true } }
        await store.reload(now: now)
        XCTAssertTrue(heard.withLock { $0 })
        XCTAssertEqual(store.films.count, 1)
    }

    /// A screening still inside the 30-minute grace survives the same path —
    /// the fix must prune, not blank the listing outright.
    func testReloadKeepsAScreeningStillInsideTheGraceWindow() async throws {
        let now = Date()
        let (date, time) = warsawDateAndTime(now.addingTimeInterval(-10 * 60))
        let payload = [film(date: date, time: time)]

        URLProtocolStub.handler = { request in
            request.url!.path.hasSuffix("/cinemas")
                ? .init(statusCode: 404, headers: [:], body: Data())
                : jsonResponse(payload)
        }

        let store = RepertoireStore(base: deployment, citySlug: city, session: URLProtocolStub.session(), cache: cache, posters: .throwaway(), clock: FixedClock.reference)
        await store.reload(now: now)

        XCTAssertEqual(store.films.count, 1,
                        "a screening only 10 minutes in the past is still inside the 30-minute grace and must survive")
    }

    // MARK: - A warm start from the disk cache

    /// A warm start fills an empty listing from the disk cache, and never replaces one already showing.
    func testAWarmStartFillsOnlyAnEmptyListing() {
        let now = Date()
        let (date, time) = warsawDateAndTime(now.addingTimeInterval(60 * 60))
        let first = [film(date: date, time: time, title: "First")]
        cache.save(first, deployment: deployment, city: city, lastModified: "first-tag")
        let store = RepertoireStore(base: deployment, citySlug: city, session: URLProtocolStub.session(), cache: cache, posters: .throwaway(), clock: FixedClock.reference)

        store.loadCachedData(now: now)
        XCTAssertEqual(store.films.map(\.title), ["First"], "an empty listing is filled from the cache")

        cache.save([film(date: date, time: time, title: "Second")], deployment: deployment, city: city, lastModified: "second-tag")
        store.loadCachedData(now: now)
        XCTAssertEqual(store.films.map(\.title), ["First"], "a listing already showing is never replaced")
    }

    // MARK: - A cached body replayed via 304

    /// A 304 response vouches only for the BODY being unchanged since it was
    /// cached, not for it still being current — the cached body can carry a
    /// screening time that has since crossed the 30-minute cutoff.
    /// `ConditionalPayloadCache.bodyForNotModified` only hands back the cached entry
    /// when the caller is holding nothing, so a fresh store (never
    /// `loadCachedData()`-primed) is what exercises that path.
    func testReloadPrunesAStaleScreeningReplayedByA304() async throws {
        let now = Date()
        let (date, time) = warsawDateAndTime(now.addingTimeInterval(-45 * 60))
        let staleCachedPayload = [film(date: date, time: time)]
        cache.save(staleCachedPayload, deployment: deployment, city: city, lastModified: "cached-tag")

        URLProtocolStub.handler = { request in
            request.url!.path.hasSuffix("/cinemas")
                ? .init(statusCode: 404, headers: [:], body: Data())
                : .init(statusCode: 304, headers: [:], body: Data())
        }

        let store = RepertoireStore(base: deployment, citySlug: city, session: URLProtocolStub.session(), cache: cache, posters: .throwaway(), clock: FixedClock.reference)
        XCTAssertTrue(store.films.isEmpty, "precondition: a fresh store starts with no in-memory films")
        await store.reload(now: now)

        XCTAssertTrue(store.films.isEmpty,
                       "a 304-replayed cache entry with a screening 45 minutes in the past should have been pruned, got \(store.films)")
    }

    // MARK: - A reload the store kicks itself

    /// A city switch kicks its own reload, which reads the store's clock: a screening an hour after
    /// the injected instant survives it (the real clock is long past that instant, so a store reading
    /// the system's would prune it).
    func testACitySwitchReloadsAtTheStoresClock() async throws {
        let otherCity = "othercity"
        defer { cache.save([], deployment: deployment, city: otherCity, lastModified: nil) }
        let clock = FixedClock.reference
        let (date, time) = warsawDateAndTime(clock.now().addingTimeInterval(60 * 60))
        let payload = [film(date: date, time: time, title: "After The Clock")]
        URLProtocolStub.handler = { request in
            request.url!.path.hasSuffix("/cinemas")
                ? .init(statusCode: 404, headers: [:], body: Data())
                : jsonResponse(payload)
        }

        let store = RepertoireStore(base: deployment, citySlug: city, session: URLProtocolStub.session(), cache: cache, posters: .throwaway(), clock: clock)
        store.use(citySlug: otherCity)
        let landed = await pollUntil { store.loadedCitySlug == otherCity }

        XCTAssertTrue(landed)
        XCTAssertEqual(store.films.map(\.title), ["After The Clock"])
    }

    // MARK: - A response that lands after a city switch

    /// A reload for the OUTGOING city that is still in flight when the user
    /// picks another city must be dropped when it lands: it used to write the
    /// old city's films into `films`, stamp them with the NEW slug (read after
    /// the await), and save them to the new city's disk cache.
    func testSlowResponseForThePreviousCityIsDroppedAfterASwitch() async throws {
        let otherCity = "othercity"
        defer { cache.save([], deployment: deployment, city: otherCity, lastModified: nil) }
        let later = Date().addingTimeInterval(3 * 3600)
        let (date, time) = warsawDateAndTime(later)
        let oldCityFilm = film(date: date, time: time, title: "Old City Film")
        let newCityFilm = film(date: date, time: time, title: "New City Film")

        let city = city
        URLProtocolStub.handler = { request in
            let path = request.url!.path
            if path.hasSuffix("/cinemas") { return .init(statusCode: 404, headers: [:], body: Data()) }
            if path.contains("/\(city)/") {
                var slow = jsonResponse([oldCityFilm])
                slow.delay = 0.15
                return slow
            }
            return jsonResponse([newCityFilm])
        }

        let store = RepertoireStore(base: deployment, citySlug: city, session: URLProtocolStub.session(), cache: cache, posters: .throwaway(), clock: FixedClock.reference)
        let slowReload = Task { await store.reload(now: FixedClock.reference.now()) }
        let slowRequestOnTheWire = await pollUntil { URLProtocolStub.requestedURLs.contains { $0.path.contains("/\(self.city)/") } }
        XCTAssertTrue(slowRequestOnTheWire)
        store.use(citySlug: otherCity)
        await slowReload.value
        let newCityLanded = await pollUntil { store.films.map(\.title) == ["New City Film"] }
        XCTAssertTrue(newCityLanded)

        XCTAssertEqual(store.films.map(\.title), ["New City Film"])
        XCTAssertEqual(store.loadedCitySlug, otherCity)
        XCTAssertEqual(cache.load(deployment: deployment, city: otherCity)?.map(\.title), ["New City Film"])
    }
}

// MARK: - Fixtures

/// A film with one showtime at `time` (`HH:mm`, `.warsaw`) on `date`
/// (`yyyy-MM-dd`, `.warsaw`) — everything else is filler.
private func film(date: String, time: String, title: String = "Test Film") -> Film {
    Film(
        title: title,
        posterURL: nil,
        fallbackPosterURLs: [],
        runtimeMinutes: 100,
        releaseYear: 2026,
        genres: [],
        ageRating: nil,
        ratings: .empty,
        countries: [],
        directors: [],
        cast: [],
        showings: [
            DayShowings(date: date, label: "Dziś", cinemas: [
                CinemaShowings(cinema: "Kino Test", cinemaURL: nil, showtimes: [
                    Showtime(time: time, format: "2D", room: nil, bookingURL: nil)
                ])
            ])
        ]
    )
}

/// `moment`'s `yyyy-MM-dd`/`HH:mm` in `.warsaw`, the pair `prunedPastShowings`
/// parses back via `ShowtimeClock.wallClockDate`.
private func warsawDateAndTime(_ moment: Date) -> (date: String, time: String) {
    var calendar = Calendar(identifier: .gregorian)
    calendar.timeZone = .warsaw
    let c = calendar.dateComponents([.year, .month, .day, .hour, .minute], from: moment)
    let date = String(format: "%04d-%02d-%02d", c.year!, c.month!, c.day!)
    let time = String(format: "%02d:%02d", c.hour!, c.minute!)
    return (date, time)
}

private func jsonResponse(_ films: [Film]) -> URLProtocolStub.Response {
    .init(statusCode: 200, headers: [:], body: try! JSONEncoder().encode(films))
}
