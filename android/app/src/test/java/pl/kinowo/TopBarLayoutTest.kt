package pl.kinowo

import org.junit.Assert.assertFalse
import org.junit.Assert.assertTrue
import org.junit.Test
import pl.kinowo.filter.DateFilter
import pl.kinowo.ui.BarLayout
import pl.kinowo.ui.TopBarLayout

class TopBarLayoutTest {

    @Test
    fun narrowPortraitPhoneKeepsSearchFloating() {
        assertFalse(TopBarLayout.searchInline(360))
        assertFalse(TopBarLayout.searchInline(411))
        assertFalse(TopBarLayout.searchInline(440))
    }

    @Test
    fun wideScreensInlineSearch() {
        assertTrue(TopBarLayout.searchInline(640)) // phone landscape
        assertTrue(TopBarLayout.searchInline(800)) // tablet portrait
        assertTrue(TopBarLayout.searchInline(1280)) // tablet landscape
    }

    @Test
    fun thresholdIsInclusive() {
        assertFalse(TopBarLayout.searchInline(599))
        assertTrue(TopBarLayout.searchInline(600))
    }

    @Test
    fun wideRowFillsEveryPillIncludingWszystkie() {
        // Landscape phones / tablets: all four pills share the row equally, so
        // "Wszystkie" (Anytime) stretches to the same width as the others.
        assertTrue(TopBarLayout.datePillFillsRow(DateFilter.Anytime, BarLayout.Wide))
        assertTrue(TopBarLayout.datePillFillsRow(DateFilter.Today, BarLayout.Wide))
    }

    @Test
    fun narrowRowFillsDatedPillsKeepsWszystkieIntrinsic() {
        // Portrait phones: the three dated pills get weight and so fill the width
        // left between 🎬 and Filtry, while "Wszystkie" keeps its intrinsic width.
        assertTrue(TopBarLayout.datePillFillsRow(DateFilter.Today, BarLayout.Narrow))
        assertFalse(TopBarLayout.datePillFillsRow(DateFilter.Anytime, BarLayout.Narrow))
    }
}
