import Observation
import SwiftUI

/// The listing's momentary feedback: the day name flashed on each day change, and the
/// once-a-day swipe hint (see `SwipeHint`). Owns what is showing and the tasks that
/// retire it; `TransientFeedbackOverlay` draws it.
@MainActor
@Observable
final class TransientFeedback {
    /// Brief day-name label flashed mid-screen on each day change, so the user
    /// gets feedback on which day they landed on.
    private(set) var dayLabel: String?
    private(set) var showSwipeHint = false
    /// Evaluated once per appearance, the moment the first repertoire load lands.
    @ObservationIgnored private var swipeHintEvaluated = false
    @ObservationIgnored private var dayLabelTask: Task<Void, Never>?
    @ObservationIgnored private var swipeHintTask: Task<Void, Never>?

    /// A day change: flash the new day's name and retire the onboarding hint.
    func didChangeDay(label: String) {
        showDayLabel(label)
        swipeHintTask?.cancel()
        withAnimation(.easeInOut(duration: 0.2)) { showSwipeHint = false }
    }

    /// Flash the given day label in the middle of the screen for ~0.7 s,
    /// then fade it out over 0.2 s. Cancels any previous fade-out task so
    /// back-to-back swipes don't leave the label stuck.
    private func showDayLabel(_ text: String) {
        dayLabelTask?.cancel()
        withAnimation(.easeInOut(duration: 0.1)) { dayLabel = text }
        dayLabelTask = Task { @MainActor in
            try? await Task.sleep(for: .milliseconds(700))
            if Task.isCancelled { return }
            withAnimation(.easeInOut(duration: 0.2)) { dayLabel = nil }
        }
    }

    /// Evaluate (at most once per appearance) whether to flash the swipe hint,
    /// and if so show it for ~2.5 s. No-op until the first repertoire load has
    /// landed; the date gate + first-swipe rule live in `SwipeHint`.
    func maybeShowSwipeHint(hasFilms: Bool, prefs: UserPreferences, now: Date) {
        guard !swipeHintEvaluated, hasFilms else { return }
        swipeHintEvaluated = true
        let today = SwipeHint.dayKey(now)
        guard SwipeHint.shouldShow(
            hasSwiped: prefs.hasSwipedScreens,
            lastShownDate: prefs.swipeHintShownDate,
            today: today
        ) else { return }
        prefs.markSwipeHintShown(today)
        withAnimation(.easeInOut(duration: 0.2)) { showSwipeHint = true }
        swipeHintTask?.cancel()
        swipeHintTask = Task { @MainActor in
            try? await Task.sleep(for: .milliseconds(2500))
            if Task.isCancelled { return }
            withAnimation(.easeInOut(duration: 0.3)) { showSwipeHint = false }
        }
    }
}

/// The swipe hint, which takes precedence over the momentary day label so the two
/// pills never stack.
struct TransientFeedbackOverlay: View {
    let feedback: TransientFeedback

    var body: some View {
        if feedback.showSwipeHint {
            SwipeHintOverlay()
                .allowsHitTesting(false)
                .transition(.opacity.combined(with: .scale(scale: 0.9)))
        } else if let label = feedback.dayLabel {
            DayLabelOverlay(text: label)
                .allowsHitTesting(false)
                .transition(.opacity.combined(with: .scale(scale: 0.9)))
        }
    }
}
