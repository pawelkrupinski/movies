import XCTest
@testable import KinowoCore

/// `LaunchEnvironment` is the value the composition root reads from the process once and hands down:
/// every `KINOWO_*` hook is asked of it, never of `ProcessInfo`.
final class LaunchEnvironmentTests: XCTestCase {

    private let launch = LaunchEnvironment(variables: ["KINOWO_TUNING": "", "KINOWO_UITEST_FIXTURE": "1", "KINOWO_FORCE_DETECTED_CITY": "poznan"])

    func testAHookIsSetWhateverItsValue() {
        XCTAssertTrue(launch.isSet("KINOWO_TUNING"), "an empty value is still set")
        XCTAssertTrue(launch.isSet("KINOWO_UITEST_FIXTURE"))
        XCTAssertFalse(launch.isSet("KINOWO_CLEAR_CITY"))
    }

    func testAFlagIsOnOnlyAsOne() {
        XCTAssertTrue(launch.isOn("KINOWO_UITEST_FIXTURE"))
        XCTAssertFalse(launch.isOn("KINOWO_TUNING"), "set but not \"1\"")
        XCTAssertFalse(launch.isOn("KINOWO_FORCE_DETECTED_CITY"))
        XCTAssertFalse(launch.isOn("KINOWO_CLEAR_CITY"))
    }

    func testAValueIsReadAsGiven() {
        XCTAssertEqual(launch.value("KINOWO_FORCE_DETECTED_CITY"), "poznan")
        XCTAssertNil(launch.value("KINOWO_UITEST_DEEPLINK"))
    }

    func testTheEmptyLaunchHasNoHooksNoResourcesAndNoVersion() {
        let empty = LaunchEnvironment.empty
        XCTAssertFalse(empty.isSet("KINOWO_TUNING"))
        XCTAssertNil(empty.resources)
        XCTAssertEqual(empty.appVersion, "")
    }
}
