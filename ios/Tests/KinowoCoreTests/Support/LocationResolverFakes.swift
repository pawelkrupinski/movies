// The CoreLocation seam's test doubles for `LocationCityResolverTests`: compiled
// only where CoreLocation is (not on swift-corelibs, the Linux CI).
#if canImport(CoreLocation)
import CoreLocation
import os
import XCTest
@testable import KinowoCore

/// Records the CoreLocation commands the resolver issues instead of performing
/// them, so a test can assert both WHAT it asked for and WHEN.
final class RecordingLocationRequester: LocationRequesting {
    var authorizationStatus: CLAuthorizationStatus
    /// The fix CoreLocation is holding — what the resolver's `readHeldFix` reads.
    let heldFix: HeldFix
    private(set) var authorizationRequests = 0
    private(set) var locationRequests = 0

    var mainThreadLocationReads: Int { heldFix.mainThreadReads }

    init(status: CLAuthorizationStatus, location: CLLocation? = nil) {
        authorizationStatus = status
        heldFix = HeldFix(location)
    }

    func requestWhenInUseAuthorization() { authorizationRequests += 1 }
    func requestLocation() { locationRequests += 1 }
}

/// The fix CoreLocation is holding, as `CLLocationManager.location` would
/// report it (`nil` is a manager that has never had one), read off the main
/// thread by the resolver — so `Sendable`, its read count behind a lock.
final class HeldFix: Sendable {
    private let fix: CLLocation?
    /// How many reads happened ON THE MAIN THREAD. The real getter is a
    /// synchronous XPC round trip to locationd, which can stall for most of a
    /// minute (a freshly booted device), so any read there freezes the UI.
    private let mainThreadReadCount = OSAllocatedUnfairLock(initialState: 0)

    init(_ fix: CLLocation?) { self.fix = fix }

    var mainThreadReads: Int { mainThreadReadCount.withLock { $0 } }

    func read() -> CLLocation? {
        if Thread.isMainThread { mainThreadReadCount.withLock { $0 += 1 } }
        return fix
    }
}

extension LocationCityResolver {
    /// A resolver over `requester` that reads the fix it holds.
    convenience init(requester: RecordingLocationRequester, clock: any Clock = SystemClock(),
                     authorizationTimeout: TimeInterval, fixTimeout: TimeInterval) {
        let heldFix = requester.heldFix
        self.init(requester: requester, readHeldFix: { heldFix.read() }, clock: clock,
                  authorizationTimeout: authorizationTimeout, fixTimeout: fixTimeout)
    }
}

/// The "user granted when-in-use" status. `.authorizedWhenInUse` doesn't exist
/// on macOS, where `swift test` runs, and the resolver treats the two grants
/// identically — so the suite names whichever one the platform has.
#if os(iOS)
let granted = CLAuthorizationStatus.authorizedWhenInUse
#else
let granted = CLAuthorizationStatus.authorizedAlways
#endif

/// Resumes a continuation once, with whichever answer arrives first.
final class LockedAnswer<T: Sendable>: Sendable {
    private let pending = OSAllocatedUnfairLock<CheckedContinuation<T?, Never>?>(initialState: nil)

    func arm(_ continuation: CheckedContinuation<T?, Never>) { pending.withLock { $0 = continuation } }

    /// Whether this answer was the first.
    @discardableResult
    func resume(_ answer: T?) -> Bool {
        let continuation = pending.withLock { pending in
            defer { pending = nil }
            return pending
        }
        continuation?.resume(returning: answer)
        return continuation != nil
    }
}
#endif
