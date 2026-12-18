import Foundation
@testable import KinowoCore

/// A clock stopped at one instant: what a store's own reloads (a city switch) read as `now`.
struct FixedClock: Clock {
    let instant: Date
    func now() -> Date { instant }

    /// 2026-11-21 12:00 UTC, the instant the stores' tests reason at.
    static let reference = FixedClock(instant: Date(timeIntervalSince1970: 1_795_262_400))
}
