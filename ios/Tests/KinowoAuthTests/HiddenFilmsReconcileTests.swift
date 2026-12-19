import XCTest
@testable import KinowoAuth

/// The hidden-films decisions StateSyncService dispatches on, as plain values.
final class HiddenFilmsReconcileTests: XCTestCase {
    private let answer = HiddenFilmsResult(hiddenFilms: ["A", "B"], etag: "e1", lastModified: "m1")
    private let kept = HiddenFilmsValidators.kept(etag: "e1", lastModified: "m1")

    func testARefreshReplacesTheSetWithItsValidatorsAndNotModifiedWritesNothing() {
        XCTAssertNil(refreshPlan(.notModified))
        XCTAssertEqual(HiddenFilmsWrites(films: ["A", "B"], queue: nil, validators: kept), refreshPlan(.current(answer)))
    }

    func testAFirstUnionQueuesEachLocalOnlyTitleAfterTheQueue() {
        XCTAssertEqual(HiddenFilmsWrites(films: ["A", "B", "C", "D"], queue: [.unhidden("Z"), .hidden("C"), .hidden("D")], validators: kept),
                       unionPlan(local: ["A", "D", "C"], remote: answer, queued: [.unhidden("Z")]))
        XCTAssertEqual(HiddenFilmsWrites(films: ["A", "B"], queue: nil, validators: kept),
                       unionPlan(local: ["A"], remote: answer, queued: []))
    }

    func testAWritesValidatorsAreKeptOnlyForTheLastOneOwedMatchingTheLocalSet() {
        XCTAssertEqual(kept, validatorsAfterWrite(answer, remaining: [], local: ["A", "B"]))
        XCTAssertEqual(.dropped, validatorsAfterWrite(answer, remaining: [.clearedAll], local: ["A", "B"]))
        XCTAssertEqual(.dropped, validatorsAfterWrite(answer, remaining: [], local: ["A"]))
        XCTAssertEqual(.dropped, validatorsAfterWrite(nil, remaining: [], local: ["A", "B"]))
    }
}
