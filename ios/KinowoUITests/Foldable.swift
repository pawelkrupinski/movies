import XCTest

/// Whether the device under test folds: the system reports a hinge, which only
/// a foldable (the "iPhone Duo" simulator) does. `XCUIDevice.hinge` exists only
/// in the iOS 27 SDK (Swift 6.4); the CI runners' Xcode 26 has no such member,
/// and the UI tests did not compile there (Order independence #154). No
/// simulator of that SDK folds, so it answers false, as the app's own
/// `HingeReader` does.
enum Foldable {
    @MainActor
    static var isDevice: Bool {
        #if compiler(>=6.4)
        return XCUIDevice.shared.hinge != nil
        #else
        return false
        #endif
    }
}
