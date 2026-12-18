import Foundation
import Synchronization
@testable import KinowoCore

/// A clock a test moves by hand: it reads as `start` until `advance(by:)` says otherwise.
final class SteppedClock: Clock {
    private let instant: Mutex<Date>

    init(start: Date) { instant = Mutex(start) }

    func now() -> Date { instant.withLock { $0 } }

    func advance(by seconds: TimeInterval) { instant.withLock { $0 = $0.addingTimeInterval(seconds) } }
}
