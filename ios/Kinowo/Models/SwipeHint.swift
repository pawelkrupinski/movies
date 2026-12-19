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
    static func shouldShow(hasSwiped: Bool, lastShownDate: String, today: String) -> Bool {
        !hasSwiped && lastShownDate != today
    }

    /// What the listing does with the hint when it asks: wait (it already asked this appearance, or no
    /// repertoire has landed yet), note that it asked and show nothing, or note it and show the hint.
    enum Verdict: Equatable { case wait, skip, show }

    static func verdict(evaluated: Bool, hasFilms: Bool, hasSwiped: Bool, lastShownDate: String, today: String) -> Verdict {
        guard !evaluated, hasFilms else { return .wait }
        return shouldShow(hasSwiped: hasSwiped, lastShownDate: lastShownDate, today: today) ? .show : .skip
    }

    /// `yyyy-MM-dd` in the given calendar — the granularity of the once-a-day
    /// gate. Built from `DateComponents` rather than a `DateFormatter` so the
    /// key is locale-independent and cheap to compute.
    static func dayKey(_ date: Date, calendar: Calendar = .current) -> String {
        let dateComponents = calendar.dateComponents([.year, .month, .day], from: date)
        return String(format: "%04d-%02d-%02d", dateComponents.year ?? 0, dateComponents.month ?? 0, dateComponents.day ?? 0)
    }
}
