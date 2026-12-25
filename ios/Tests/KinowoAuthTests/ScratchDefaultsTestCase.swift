import XCTest

/// A test class over a scratch `UserDefaults` suite of its own, `defaults`: made
/// empty before each test and discarded after it (`UserDefaults.scratch`), named
/// after the class so no two classes share one.
@MainActor
open class ScratchDefaultsTestCase: XCTestCase {
    public var defaults: UserDefaults!

    private var suite: String { String(describing: type(of: self)) }

    override open func setUp() async throws {
        try await super.setUp()
        defaults = .scratch(suiteName: suite)
    }

    override open func tearDown() async throws {
        defaults.discardScratch(suiteName: suite)
        try await super.tearDown()
    }
}
