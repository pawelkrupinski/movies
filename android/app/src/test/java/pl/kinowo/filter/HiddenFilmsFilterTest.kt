package pl.kinowo.filter

import org.junit.Assert.assertEquals
import org.junit.Test

class HiddenFilmsFilterTest {
    private val hidden = setOf("zorro", "Alien", "bambi", "Aliens")

    @Test
    fun anEmptyOrBlankQueryListsEveryTitleAlphabeticallyIgnoringCase() {
        val all = listOf("Alien", "Aliens", "bambi", "zorro")
        assertEquals(all, HiddenFilmsFilter.matching(hidden, ""))
        assertEquals(all, HiddenFilmsFilter.matching(hidden, "   "))
    }

    @Test
    fun aQueryIsATrimmedCaseInsensitiveSubstring() {
        assertEquals(listOf("Alien", "Aliens"), HiddenFilmsFilter.matching(hidden, " ALIEN "))
        assertEquals(listOf("bambi"), HiddenFilmsFilter.matching(hidden, "amb"))
        assertEquals(emptyList<String>(), HiddenFilmsFilter.matching(hidden, "xyz"))
    }
}
