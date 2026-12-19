import XCTest
@testable import KinowoCore

/// What the location resolver decides from a fix and a clock it was handed.
final class FixPolicyTests: XCTestCase {

    func testAHeldFixIsUsedUpToItsMaxAge() {
        guard case .use(let fix, age: let age) = HeldFixRoute.of(("fix", 600), maxAge: 900) else { return XCTFail("recent") }
        XCTAssertEqual(fix, "fix")
        XCTAssertEqual(age, 600)
        guard case .use = HeldFixRoute.of(("fix", 900), maxAge: 900) else { return XCTFail("exactly at the limit still counts") }
    }

    func testAnOldOrMissingHeldFixAsksForAFreshOne() {
        guard case .askFresh = HeldFixRoute.of(("fix", 901), maxAge: 900) else { return XCTFail("old") }
        guard case .askFresh = HeldFixRoute<String>.of(nil, maxAge: 900) else { return XCTFail("none held") }
    }

    func testOnlyATransientFailureWithTimeLeftIsAskedAgain() {
        let now = Date(timeIntervalSince1970: 1_000)
        let later = now.addingTimeInterval(5)
        XCTAssertEqual(FixRetry.of(transient: true, deadline: later, now: now), .askAgain)
        XCTAssertEqual(FixRetry.of(transient: false, deadline: later, now: now), .giveUp, "a final error")
        XCTAssertEqual(FixRetry.of(transient: true, deadline: now, now: now), .giveUp, "out of time")
        XCTAssertEqual(FixRetry.of(transient: true, deadline: nil, now: now), .giveUp, "no deadline armed")
    }
}
