import XCTest
import KinowoTestSupport
@testable import KinowoCore

/// The catalog is persisted to local storage (`UserDefaults`) so a relaunch
/// starts from the last fetch, not the bundled seed. A fresh `CatalogCache` over
/// the same store reads back exactly what a prior one saved — the relaunch path.
final class CatalogCacheTests: XCTestCase {

    private var defaults: UserDefaults!
    private static let suite = "CatalogCacheTests"

    override func setUp() {
        super.setUp()
        defaults = .scratch(suiteName: Self.suite)
    }

    override func tearDown() {
        defaults.discardScratch(suiteName: Self.suite)
        super.tearDown()
    }

    func testEmptyUntilSaved() {
        XCTAssertNil(CatalogCache(defaults: defaults).load())
    }

    func testSaveThenLoadRoundTripsAcrossInstances() {
        let body = #"{"countries":[],"cities":[]}"#
        CatalogCache(defaults: defaults).save(body: body, etag: "\"abc123\"")

        // A fresh instance over the same store — exactly what the next launch does.
        let loaded = CatalogCache(defaults: defaults).load()
        XCTAssertEqual(loaded?.body, body)
        XCTAssertEqual(loaded?.etag, "\"abc123\"")
    }

    func testSaveOverwritesPrevious() {
        let cache = CatalogCache(defaults: defaults)
        cache.save(body: "old", etag: "\"1\"")
        cache.save(body: "new", etag: "\"2\"")
        let loaded = CatalogCache(defaults: defaults).load()
        XCTAssertEqual(loaded?.body, "new")
        XCTAssertEqual(loaded?.etag, "\"2\"")
    }
}

/// The bundled `catalog-seed.json` is read through the cache, so the store holds no file read of its own.
final class CatalogCacheSeedTests: XCTestCase {
    private let seed = #"{"etag":"\"seed\"","catalog":{"countries":[],"cities":[]}}"#

    func testReadsTheSeedBundledInTheGivenBundle() throws {
        let directory = ScratchDirectory.make("CatalogSeed")
        try seed.write(to: directory.appendingPathComponent("catalog-seed.json"), atomically: true, encoding: .utf8)
        let bundle = try XCTUnwrap(Bundle(url: directory))

        let data = CatalogCache(defaults: .scratch(suiteName: "CatalogCacheSeedTests")).loadSeed(from: bundle)

        XCTAssertEqual(data.flatMap { String(data: $0, encoding: .utf8) }, seed)
    }

    func testNoSeedWithoutABundleOrWithoutTheResource() throws {
        let cache = CatalogCache(defaults: .scratch(suiteName: "CatalogCacheSeedTests"))
        XCTAssertNil(cache.loadSeed(from: nil))
        let empty = try XCTUnwrap(Bundle(url: ScratchDirectory.make("CatalogSeed")))
        XCTAssertNil(cache.loadSeed(from: empty))
    }
}
