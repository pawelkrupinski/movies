import XCTest
import KinowoTestSupport

/// A test class over a scratch `UserDefaults` suite of its own, `defaults`: made
/// empty before each test and discarded after it (`UserDefaults.scratch`), named
/// after the class so no two classes share one.
@MainActor
class ScratchDefaultsTestCase: XCTestCase {
    var defaults: UserDefaults!

    private var suite: String { String(describing: type(of: self)) }

    override func setUp() async throws {
        try await super.setUp()
        defaults = .scratch(suiteName: suite)
    }

    override func tearDown() async throws {
        defaults.discardScratch(suiteName: suite)
        try await super.tearDown()
    }
}
