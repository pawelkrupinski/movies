import XCTest
@testable import KinowoCore

/// The first-launch gate's moves between resolving, confirming a found city and choosing from the list.
final class CityGateStageTests: XCTestCase {

    private let poznan = City(slug: "poznan", name: "Poznań", lat: 52.4, lon: 16.9, country: "pl")

    func testAForcedCityIsConfirmedAtOnceWhateverTheUserIsOwed() {
        XCTAssertEqual(CityGateStage.start(forced: poznan, awaitingExplicitPick: false), .confirming(poznan))
        XCTAssertEqual(CityGateStage.start(forced: poznan, awaitingExplicitPick: true), .confirming(poznan))
    }

    func testAUserWhoNamedACountryIsOwedTheListNotAFix() {
        XCTAssertEqual(CityGateStage.start(forced: nil, awaitingExplicitPick: true), .choosing(nearest: nil))
    }

    func testOtherwiseTheGateAsksTheResolver() {
        XCTAssertEqual(CityGateStage.start(forced: nil, awaitingExplicitPick: false), .resolving)
    }

    func testTheResolversAnswerIsAConfirmationOrTheList() {
        XCTAssertEqual(CityGateStage.located(poznan), .confirming(poznan))
        XCTAssertEqual(CityGateStage.located(nil), .choosing(nearest: nil))
    }

    func testChoosingAnotherKeepsTheOfferedCityAsTheNearest() {
        XCTAssertEqual(CityGateStage.confirming(poznan).choosingOther(), .choosing(nearest: poznan))
        XCTAssertEqual(CityGateStage.resolving.choosingOther(), .resolving, "nothing was offered")
        XCTAssertEqual(CityGateStage.choosing(nearest: nil).choosingOther(), .choosing(nearest: nil))
    }
}
