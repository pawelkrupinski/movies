import XCTest
import KinowoTestSupport
@testable import KinowoCore
@testable import KinowoAuth

/// What the catalog the app runs off is, and how a fetch's answer moves it: where a launch starts
/// (persisted fetch, else the bundled seed, else the compile-time registry) and what each answer to
/// `GET /api/catalog` does to the one held.
final class CatalogSnapshotTests: XCTestCase {

    private func catalog(country: String, city: String) -> String {
        #"{"countries":[{"code":"\#(country)","name":"N","baseUrl":"https://example.test/\#(country)","language":"en","brand":"B","timezone":"Europe/London"}],"#
            + #""cities":[{"slug":"\#(city)","name":"\#(city)","lat":51.5,"lon":-0.1,"country":"\#(country)"}]}"#
    }

    private func seed(etag: String, country: String, city: String) -> Data {
        let quoted = String(data: try! JSONEncoder().encode(etag), encoding: .utf8)!
        return Data(#"{"etag":\#(quoted),"catalog":\#(catalog(country: country, city: city))}"#.utf8)
    }

    // MARK: - Where a launch starts

    func testTheLastPersistedFetchWinsOverTheSeed() {
        let snapshot = CatalogSnapshot.launch(persisted: (catalog(country: "uk", city: "persisted"), "\"p\""),
                                              seed: seed(etag: "\"s\"", country: "de", city: "seeded"))
        XCTAssertEqual(snapshot.cities.map(\.slug), ["persisted"])
        XCTAssertEqual(snapshot.etag, "\"p\"")
    }

    func testTheSeedIsReadOnlyWhenNothingPersistedDecodes() {
        var seedReads = 0
        _ = CatalogSnapshot.launch(persisted: (catalog(country: "uk", city: "persisted"), nil), seed: { seedReads += 1; return nil }())
        XCTAssertEqual(seedReads, 0, "the bundled file is not read when a persisted fetch decodes")
        let fromSeed = CatalogSnapshot.launch(persisted: ("not json", "\"p\""), seed: seed(etag: "\"s\"", country: "de", city: "seeded"))
        XCTAssertEqual(fromSeed.cities.map(\.slug), ["seeded"])
        XCTAssertEqual(fromSeed.etag, "\"s\"", "the seed's own ETag, so the first fetch is a 304 when the app is current")
    }

    func testWithNeitherTheCompileTimeRegistryRunsWithNoETag() {
        for seed in [nil, Data("garbage".utf8)] {
            let snapshot = CatalogSnapshot.launch(persisted: nil, seed: seed)
            XCTAssertEqual(snapshot.cities, City.all)
            XCTAssertEqual(snapshot.countries.map(\.code), Country.all.map(\.code))
            XCTAssertNil(snapshot.etag)
        }
    }

    // MARK: - The request

    func testTheRequestIsConditionalOnTheETagHeld() {
        let base = URL(string: "https://kinowo.net")!
        let held = CatalogSnapshot.request(baseURL: base, etag: "\"e\"")
        XCTAssertEqual(held.url?.absoluteString, "https://kinowo.net/api/catalog")
        XCTAssertEqual(held.value(forHTTPHeaderField: "If-None-Match"), "\"e\"")
        XCTAssertEqual(held.value(forHTTPHeaderField: "User-Agent"), KinowoUserAgent.value)
        XCTAssertNil(CatalogSnapshot.request(baseURL: base, etag: nil).value(forHTTPHeaderField: "If-None-Match"))
    }

    // MARK: - What an answer does

    func testA304LeavesTheCatalogHeld() {
        guard case .unchanged = CatalogSnapshot.reply(.success((Data(), httpAnswer(304)))) else { return XCTFail("304") }
    }

    func testA2xxWithACatalogReplacesIt() throws {
        let body = catalog(country: "de", city: "berlin")
        guard case .fresh(let fetched, body: let persisted) = CatalogSnapshot.reply(.success((Data(body.utf8), httpAnswer(200, headers: ["Etag": "\"new\""])))) else {
            return XCTFail("a decodable 200 is fresh")
        }
        XCTAssertEqual(fetched.cities.map(\.slug), ["berlin"])
        XCTAssertEqual(fetched.etag, "\"new\"")
        XCTAssertEqual(persisted, body)
    }

    func testAnythingElseIsIgnored() {
        let good = Data(catalog(country: "de", city: "berlin").utf8)
        for (data, response) in [(good, httpAnswer(500)), (good, httpAnswer(404)), (Data("<html>".utf8), httpAnswer(200)), (good, URLResponse())] as [(Data, URLResponse)] {
            guard case .ignored = CatalogSnapshot.reply(.success((data, response))) else { return XCTFail("\(response)") }
        }
        guard case .ignored = CatalogSnapshot.reply(.failure(URLError(.notConnectedToInternet))) else { return XCTFail("offline") }
    }
}
