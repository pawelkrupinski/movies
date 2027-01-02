package pl.kinowo

import org.junit.Assert.assertFalse
import org.junit.Assert.assertTrue
import org.junit.Test
import pl.kinowo.ui.ScreenSwipes
import pl.kinowo.ui.SwipeHint

class SwipeHintTest {

    @Test
    fun showsWhenNeverSwipedAndNotShownToday() {
        assertTrue(SwipeHint.shouldShow(ScreenSwipes.NeverMade, lastShownDate = "", today = "2026-05-31"))
        assertTrue(SwipeHint.shouldShow(ScreenSwipes.NeverMade, lastShownDate = "2026-05-30", today = "2026-05-31"))
    }

    @Test
    fun hiddenOnceAlreadyShownToday() {
        assertFalse(SwipeHint.shouldShow(ScreenSwipes.NeverMade, lastShownDate = "2026-05-31", today = "2026-05-31"))
    }

    @Test
    fun neverShownAgainAfterFirstSwipe() {
        // Even on a fresh day, a user who has swiped never sees the hint again.
        assertFalse(SwipeHint.shouldShow(ScreenSwipes.Made, lastShownDate = "", today = "2026-05-31"))
        assertFalse(SwipeHint.shouldShow(ScreenSwipes.Made, lastShownDate = "2026-05-30", today = "2026-05-31"))
    }
}
