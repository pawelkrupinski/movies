import XCTest
import KinowoTestSupport
@testable import KinowoCore
@testable import KinowoNetworking

/// `DetailsStore.reload()` racing a city switch — the same late-landing
/// hazard `RepertoireStoreReloadPruningTests` covers for the repertoire.
@MainActor
final class DetailsStoreCitySwitchTests: XCTestCase {

    private let deployment = URL(string: "https://details-switch-test.invalid")!
    private let city = "detailscity"
    private let otherCity = "otherdetailscity"
    /// One instance for the whole case: saves and reads are ordered per cache.
    private let directory = ConditionalPayloadCache<FilmDetails>.scratchDirectory()
    private lazy var cache = ConditionalPayloadCache<FilmDetails>.details(in: directory)

    override func tearDown() {
        ConditionalPayloadCache<FilmDetails>.discardScratchDirectory(directory)
        URLProtocolStub.handler = nil
        super.tearDown()
    }

    func testSlowResponseForThePreviousCityIsDroppedAfterASwitch() async throws {
        let oldCity = [FilmDetails(title: "Old City Film", originalTitle: nil, synopsis: "old", trailerURLs: [])]
        let newCity = [FilmDetails(title: "New City Film", originalTitle: nil, synopsis: "new", trailerURLs: [])]
        let slowCity = city
        URLProtocolStub.handler = { request in
            let isOld = request.url!.path.contains("/\(slowCity)/")
            var response = URLProtocolStub.Response(
                statusCode: 200, headers: [:], body: try! JSONEncoder().encode(isOld ? oldCity : newCity))
            if isOld { response.delay = 0.15 }
            return response
        }

        let store = DetailsStore(base: deployment, citySlug: city, session: URLProtocolStub.session(), cache: cache, clock: FixedClock.reference)
        let slowReload = Task { await store.reload(now: FixedClock.reference.now()) }
        let slowRequestOnTheWire = await pollUntil { URLProtocolStub.requestedURLs.contains { $0.path.contains("/\(slowCity)/") } }
        XCTAssertTrue(slowRequestOnTheWire)
        store.use(citySlug: otherCity)
        await slowReload.value
        let newCityLanded = await pollUntil { store.details(for: "New City Film") != nil }
        XCTAssertTrue(newCityLanded)

        XCTAssertNil(store.details(for: "Old City Film"))
        XCTAssertNotNil(store.details(for: "New City Film"))
        XCTAssertEqual(cache.load(deployment: deployment, city: otherCity)?.map(\.title), ["New City Film"])
    }

    /// A city switch drops the OUTGOING city's details at once, as
    /// `RepertoireStore` drops its films — the detail screen must not show
    /// the previous city's synopsis for a same-titled film while the new
    /// city's fetch is in flight.
    func testACitySwitchDropsThePreviousCitysDetailsImmediately() async throws {
        let oldCity = [FilmDetails(title: "Shared Title", originalTitle: nil, synopsis: "old city", trailerURLs: [])]
        let store = DetailsStore(base: deployment, citySlug: city, session: URLProtocolStub.session(), cache: cache, clock: FixedClock.reference)
        URLProtocolStub.handler = { _ in URLProtocolStub.Response(statusCode: 200, headers: [:], body: try! JSONEncoder().encode(oldCity)) }
        await store.reload(now: FixedClock.reference.now())
        XCTAssertEqual(store.details(for: "Shared Title")?.synopsis, "old city")

        URLProtocolStub.handler = { _ in
            var response = URLProtocolStub.Response(statusCode: 200, headers: [:], body: Data("[]".utf8))
            response.delay = 0.3
            return response
        }
        store.use(citySlug: otherCity)

        XCTAssertNil(store.details(for: "Shared Title"))
    }
}
