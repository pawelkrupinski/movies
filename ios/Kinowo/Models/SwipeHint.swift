import Foundation

/// Decides when to surface the "swipe to change the day" onboarding hint.
///
/// The selected day is changed only by swiping the grid left/right (there's no
/// other affordance), so first-time users get a once-a-day nudge until they
/// discover the gesture. The rule is shared verbatim with the Android app's
/// `SwipeHint`:
///
///  - never again once the user has swiped at least once, and
///  - otherwise at most once per calendar day.
enum SwipeHint {
    /// Whether the user has found the swipe yet.
    enum Gesture { case undiscovered, swiped }
    /// Whether this appearance of the listing has asked already.
    enum Evaluation { case pending, done }
    /// Whether a repertoire has landed.
    enum Listing { case empty, landed }

    static func shouldShow(_ gesture: Gesture, lastShownDate: String, today: String) -> Bool {
        gesture == .undiscovered && lastShownDate != today
    }

    /// What the listing does with the hint when it asks: wait (it already asked this appearance, or no
    /// repertoire has landed yet), note that it asked and show nothing, or note it and show the hint.
    enum Verdict: Equatable { case wait, skip, show }

    static func verdict(_ evaluation: Evaluation, _ listing: Listing, _ gesture: Gesture,
                        lastShownDate: String, today: String) -> Verdict {
        guard evaluation == .pending, listing == .landed else { return .wait }
        return shouldShow(gesture, lastShownDate: lastShownDate, today: today) ? .show : .skip
    }

    /// `yyyy-MM-dd` in the given calendar — the granularity of the once-a-day
    /// gate. Built from `DateComponents` rather than a `DateFormatter` so the
    /// key is locale-independent and cheap to compute.
    static func dayKey(_ date: Date, calendar: Calendar = .current) -> String {
        let dateComponents = calendar.dateComponents([.year, .month, .day], from: date)
        return String(format: "%04d-%02d-%02d", dateComponents.year ?? 0, dateComponents.month ?? 0, dateComponents.day ?? 0)
    }
}
