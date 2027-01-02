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
    @ObservationIgnored private var swipeHintEvaluation = SwipeHint.Evaluation.pending
    @ObservationIgnored private var dayLabelTask: Task<Void, Never>?
    @ObservationIgnored private var swipeHintTask: Task<Void, Never>?

    private static let fadeSeconds = 0.2
    private static let dayLabelAppearSeconds = 0.1
    private static let dayLabelShown: Duration = .milliseconds(700)
    private static let swipeHintShown: Duration = .milliseconds(2500)
    private static let swipeHintRetireSeconds = 0.3

    /// A day change: flash the new day's name and retire the onboarding hint.
    func didChangeDay(label: String) {
        showDayLabel(label)
        swipeHintTask?.cancel()
        withAnimation(.easeInOut(duration: Self.fadeSeconds)) { showSwipeHint = false }
    }

    /// Flash the given day label in the middle of the screen for ~0.7 s,
    /// then fade it out over 0.2 s. Cancels any previous fade-out task so
    /// back-to-back swipes don't leave the label stuck.
    private func showDayLabel(_ text: String) {
        dayLabelTask?.cancel()
        withAnimation(.easeInOut(duration: Self.dayLabelAppearSeconds)) { dayLabel = text }
        dayLabelTask = retiring(after: Self.dayLabelShown) {
            withAnimation(.easeInOut(duration: Self.fadeSeconds)) { self.dayLabel = nil }
        }
    }

    /// Evaluate (at most once per appearance) whether to flash the swipe hint,
    /// and if so show it for ~2.5 s. No-op until the first repertoire load has
    /// landed; the date gate + first-swipe rule live in `SwipeHint`.
    func maybeShowSwipeHint(_ listing: SwipeHint.Listing, prefs: UserPreferences, now: Date) {
        let today = SwipeHint.dayKey(now)
        let verdict = SwipeHint.verdict(swipeHintEvaluation, listing, prefs.hasSwipedScreens ? .swiped : .undiscovered,
                                        lastShownDate: prefs.swipeHintShownDate, today: today)
        switch verdict {
        case .wait:
            break
        case .skip:
            swipeHintEvaluation = .done
        case .show:
            swipeHintEvaluation = .done
            presentSwipeHint(today: today, prefs: prefs)
        }
    }

    private func presentSwipeHint(today: String, prefs: UserPreferences) {
        prefs.markSwipeHintShown(today)
        withAnimation(.easeInOut(duration: Self.fadeSeconds)) { showSwipeHint = true }
        swipeHintTask?.cancel()
        swipeHintTask = retiring(after: Self.swipeHintShown) {
            withAnimation(.easeInOut(duration: Self.swipeHintRetireSeconds)) { self.showSwipeHint = false }
        }
    }

    /// A task that runs `retire` after `delay` unless it was cancelled meanwhile (a newer flash replaced it).
    private func retiring(after delay: Duration, _ retire: @escaping @MainActor () -> Void) -> Task<Void, Never> {
        Task { @MainActor in
            try? await Task.sleep(for: delay)
            if Task.isCancelled { return }
            retire()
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
