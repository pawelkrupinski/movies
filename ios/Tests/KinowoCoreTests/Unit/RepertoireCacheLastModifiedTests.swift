import XCTest
@testable import KinowoCore

final class RepertoireCacheLastModifiedTests: XCTestCase {

    private let poland = URL(string: "https://kinowo.net")!
    private let germany = URL(string: "https://showtimes.cc/de")!
    /// One instance for the whole case: saves and reads are ordered per cache.
    private let directory = ConditionalPayloadCache<Film>.scratchDirectory()
    private lazy var cache = ConditionalPayloadCache<Film>.repertoire(in: directory)

    override func tearDown() {
        ConditionalPayloadCache<Film>.discardScratchDirectory(directory)
        super.tearDown()
    }

    func testSaveAndLoadLastModifiedForSameDeploymentAndCity() async {
        let value = "Sun, 25 May 2026 10:00:00 GMT"
        let stamp = await cache.lastModified(at: (poland, "poznan"), afterSaving: (poland, "poznan"),
                                             stampedAs: value)
        XCTAssertEqual(stamp, value)
    }

    /// The server's `Last-Modified` is a single global value, so replaying
    /// poznań's timestamp while fetching warszawa would draw a 304 and strand
    /// the grid on the old city. A different city must therefore get no
    /// conditional header (nil).
    func testLastModifiedIsNilForADifferentCity() async {
        let stamp = await cache.lastModified(at: (poland, "warszawa"), afterSaving: (poland, "poznan"),
                                             stampedAs: "Sun, 25 May 2026 10:00:00 GMT")
        XCTAssertNil(stamp)
    }

    /// The same slug can live on two deployments, and asking the wrong one is
    /// not an error — `kinowo.net/berlin` answers `200 []` because Berlin
    /// isn't a Polish city. Replaying THAT timestamp against the German
    /// deployment drew a 304, so a deep link into Berlin came up empty even
    /// though Germany had a full listing. A deployment switch must send no
    /// conditional header.
    func testLastModifiedIsNilForADifferentDeploymentOfTheSameCity() async {
        let stamp = await cache.lastModified(at: (germany, "berlin"), afterSaving: (poland, "berlin"),
                                             stampedAs: "Sun, 26 Jul 2026 17:29:46 GMT")
        XCTAssertNil(stamp)
    }

    /// The body is bound the same way: an empty listing cached off the wrong
    /// deployment must not be painted under the right one.
    func testCachedBodyIsNilForADifferentDeploymentOfTheSameCity() {
        cache.save([], deployment: poland, city: "berlin", lastModified: nil)
        XCTAssertNil(cache.load(deployment: germany, city: "berlin"))
    }

    func testCachedBodyRoundTripsForTheDeploymentThatProducedIt() {
        cache.save([], deployment: germany, city: "berlin", lastModified: nil)
        XCTAssertEqual(cache.load(deployment: germany, city: "berlin")?.count, 0)
    }

    func testLastModifiedReturnsNilWhenNotSaved() async {
        cache.remove()
        let stamp = await cache.lastModified(deployment: poland, city: "poznan")
        XCTAssertNil(stamp)
    }

    /// Older builds kept a separate body file and meta file (the oldest meta
    /// with only city + timestamp). Neither is read any more, so what they
    /// hold reads as "nothing cached" and the next fetch is unconditional — a
    /// stale entry costs one full response, never a wrong one.
    func testAnOlderBuildsMetaFileIsIgnored() async {
        cache.remove()
        let url = directory.appendingPathComponent("repertoire-meta.txt")
        try? "berlin\nSun, 26 Jul 2026 17:29:46 GMT".write(to: url, atomically: true, encoding: .utf8)
        let stamp = await cache.lastModified(deployment: poland, city: "berlin")
        XCTAssertNil(stamp)
        XCTAssertNil(cache.load(deployment: poland, city: "berlin"))
    }
}
