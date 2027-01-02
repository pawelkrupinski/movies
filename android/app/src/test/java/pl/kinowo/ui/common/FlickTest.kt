package pl.kinowo.ui.common

import org.junit.Assert.assertEquals
import org.junit.Assert.assertNull
import org.junit.Test

class FlickTest {
    private val flick = Flick(thresholdPx = 80f, screenHeightPx = 2000f)

    @Test
    fun aThrowPastTheThresholdFliesOffInItsDirection() {
        assertEquals(-2000f, flick.targetFor(-81f))
        assertEquals(2000f, flick.targetFor(81f))
    }

    @Test
    fun aShorterDragSettlesBack() {
        assertNull(flick.targetFor(80f))
        assertNull(flick.targetFor(-80f))
    }
}
