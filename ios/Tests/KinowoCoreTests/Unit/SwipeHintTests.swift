import XCTest
@testable import KinowoCore

final class SwipeHintTests: XCTestCase {

    func testShowsWhenNeverSwipedAndNotShownToday() {
        XCTAssertTrue(SwipeHint.shouldShow(.undiscovered, lastShownDate: "", today: "2026-05-31"))
        XCTAssertTrue(SwipeHint.shouldShow(.undiscovered, lastShownDate: "2026-05-30", today: "2026-05-31"))
    }

    func testHiddenOnceAlreadyShownToday() {
        XCTAssertFalse(SwipeHint.shouldShow(.undiscovered, lastShownDate: "2026-05-31", today: "2026-05-31"))
    }

    func testNeverShownAgainAfterFirstSwipe() {
        // Even on a fresh day, a user who has swiped never sees the hint again.
        XCTAssertFalse(SwipeHint.shouldShow(.swiped, lastShownDate: "", today: "2026-05-31"))
        XCTAssertFalse(SwipeHint.shouldShow(.swiped, lastShownDate: "2026-05-30", today: "2026-05-31"))
    }

    func testDayKeyFormatsZeroPaddedYearMonthDay() {
        var cal = Calendar(identifier: .gregorian)
        cal.timeZone = TimeZone(identifier: "Europe/Warsaw")!
        let date = DateComponents(calendar: cal, year: 2026, month: 5, day: 9).date!
        XCTAssertEqual(SwipeHint.dayKey(date, calendar: cal), "2026-05-09")
    }

    // MARK: - what the listing does when it asks

    func testItWaitsUntilARepertoireHasLandedAndOnlyAsksOncePerAppearance() {
        func verdict(_ evaluation: SwipeHint.Evaluation, _ listing: SwipeHint.Listing) -> SwipeHint.Verdict {
            SwipeHint.verdict(evaluation, listing, .undiscovered, lastShownDate: "", today: "2026-05-31")
        }
        XCTAssertEqual(verdict(.pending, .empty), .wait)
        XCTAssertEqual(verdict(.done, .landed), .wait)
        XCTAssertEqual(verdict(.pending, .landed), .show)
    }

    func testAnAskThatIsNotDueIsStillNotedAsAsked() {
        XCTAssertEqual(SwipeHint.verdict(.pending, .landed, .swiped, lastShownDate: "", today: "2026-05-31"), .skip)
        XCTAssertEqual(SwipeHint.verdict(.pending, .landed, .undiscovered, lastShownDate: "2026-05-31", today: "2026-05-31"), .skip)
    }
}
