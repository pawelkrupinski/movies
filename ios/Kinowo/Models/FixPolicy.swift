import Foundation

/// The two decisions of the location resolver's fix handling that read nothing, so the resolver reads the clock
/// and the held fix, asks this, and does what it says.

/// Whether a fix CoreLocation already holds answers a city request or a fresh one is asked for: a held fix is as
/// good as a fresh one for picking a CITY if it is recent enough — nobody crosses a 100 km radius in a quarter of an
/// hour. Older than that we ask for a fresh one (the resolver still falls back to the stale fix if none lands).
enum HeldFixRoute<Fix> {
    case use(Fix, age: TimeInterval)
    case askFresh

    /// `held` is the fix and its age, nil when CoreLocation holds none.
    static func of(_ held: (fix: Fix, age: TimeInterval)?, maxAge: TimeInterval) -> HeldFixRoute {
        guard let held, held.age <= maxAge else { return .askFresh }
        return .use(held.fix, age: held.age)
    }
}

/// How a fix attempt failed: CoreLocation may still answer (`transient`), or it will not.
enum FixFailure { case transient, final }

/// What a failed fix attempt does. `kCLErrorLocationUnknown` is CoreLocation saying "not yet", not "never" — the
/// radios are warming up, which is exactly what a first launch looks like — so ask again while there is still time
/// on the deadline instead of throwing the gate away on the first stumble.
enum FixRetry: Equatable {
    case askAgain
    case giveUp

    /// `deadline` is when the in-flight request gives up, nil when none is armed.
    static func of(_ failure: FixFailure, deadline: Date?, now: Date) -> FixRetry {
        guard failure == .transient, let deadline, now < deadline else { return .giveUp }
        return .askAgain
    }
}
