package pl.kinowo.ui

/**
 * Decides when to surface the "swipe to switch screens" onboarding hint.
 *
 * There is no tab bar — Filmy / Kina are reached only by swiping the pager —
 * so first-time users get a once-a-day nudge until they discover the gesture.
 * The rule (shared verbatim with the iOS app's `SwipeHint`):
 *
 *  - never again once the user has swiped at least once, and
 *  - otherwise at most once per calendar day.
 */
/** Whether the user has ever swiped between the screens. */
enum class ScreenSwipes { NeverMade, Made }

object SwipeHint {
    fun shouldShow(swipes: ScreenSwipes, lastShownDate: String, today: String): Boolean =
        swipes == ScreenSwipes.NeverMade && lastShownDate != today
}
