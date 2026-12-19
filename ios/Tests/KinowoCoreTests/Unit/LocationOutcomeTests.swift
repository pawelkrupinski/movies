// CoreLocation isn't on swift-corelibs (Linux CI): this suite compiles to nothing there.
#if canImport(CoreLocation)
import XCTest
@testable import KinowoCore

/// What the picker's "use my location" button learns from the resolver's `Outcome`, and the UI tests' seam
/// that forces one through the launch's hook variables.
final class LocationOutcomeTests: XCTestCase {

    private let poznan = City(slug: "poznan", name: "Poznań", lat: 52.4, lon: 16.9, country: "pl")

    func testOnlyACityOutcomeNamesACity() {
        XCTAssertEqual(LocationCityResolver.Outcome.city(poznan).city, poznan)
        XCTAssertNil(LocationCityResolver.Outcome.unavailable.city)
    }

    #if DEBUG
    func testNoHookForcesNothing() {
        XCTAssertNil(LocationCityResolver.Outcome.forced(by: [:], among: [poznan]))
        XCTAssertNil(LocationCityResolver.Outcome.forced(by: ["KINOWO_FORCE_LOCATE_UNAVAILABLE": "0"], among: [poznan]))
    }

    func testAForcedCityIsFoundAmongTheCataloguedOnes() {
        XCTAssertEqual(LocationCityResolver.Outcome.forced(by: ["KINOWO_FORCE_DETECTED_CITY": "poznan"], among: [poznan]), .city(poznan))
        XCTAssertNil(LocationCityResolver.Outcome.forced(by: ["KINOWO_FORCE_DETECTED_CITY": "nowhere"], among: [poznan]))
    }

    func testTheMissIsReadFirst() {
        let both = ["KINOWO_FORCE_LOCATE_UNAVAILABLE": "1", "KINOWO_FORCE_DETECTED_CITY": "poznan"]
        XCTAssertEqual(LocationCityResolver.Outcome.forced(by: both, among: [poznan]), .unavailable)
    }
    #endif
}
#endif
