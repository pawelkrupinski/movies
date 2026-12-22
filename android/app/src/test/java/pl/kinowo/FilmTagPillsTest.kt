package pl.kinowo

import kotlinx.serialization.Serializable
import org.junit.Assert.assertEquals
import org.junit.Assert.assertFalse
import org.junit.Test
import pl.kinowo.TestData.cinema
import pl.kinowo.TestData.day
import pl.kinowo.TestData.slot
import pl.kinowo.contracts.SharedVectors
import pl.kinowo.filter.FilmTagPills
import pl.kinowo.filter.FormatTokenFilter

/** [FilmTagPills] held to `test/resources/format-tag-pills.json`, the vectors the web's
 *  FilmTagPillsSpec and PageJsBehaviourSpec and iOS's FilmTagPillsTests read too: the three
 *  clients offer the same pill rows and show the same slots. */
class FilmTagPillsTest {

    @Serializable
    private data class Vectors(
        val dimensionTokens: Set<String>,
        val screenTokens: Set<String>,
        val accessTokens: Set<String>,
        val kindOrder: List<String>,
        val impliedVersions: Map<String, String>,
        val cases: List<Case>,
    ) {
        @Serializable
        data class Row(val kind: String, val tokens: List<String>)

        @Serializable
        data class Selection(val selected: List<String>, val visible: List<Boolean>)

        @Serializable
        data class Case(
            val name: String,
            val country: String? = null,
            val formats: List<String>,
            val rows: List<Row>,
            val selections: List<Selection>,
        )
    }

    private fun impliedOf(c: Vectors.Case): String? = c.country?.let { vectors.impliedVersions[it] }

    private val vectors by lazy { SharedVectors.load("format-tag-pills.json", Vectors.serializer()) }

    @Test
    fun theKindsAreTheSharedVectorsOnes() {
        assertEquals(vectors.dimensionTokens, FormatTokenFilter.DIMENSION_TOKENS)
        assertEquals(vectors.screenTokens, FilmTagPills.SCREEN_TOKENS)
        assertEquals(vectors.accessTokens, FilmTagPills.ACCESS_TOKENS)
        assertEquals(vectors.kindOrder, FilmTagPills.Kind.entries.map { it.key })
        assertEquals(vectors.impliedVersions, FilmTagPills.IMPLIED_VERSIONS)
    }

    @Test
    fun everyCaseOffersTheSharedVectorsRows() {
        assertFalse(vectors.cases.isEmpty())
        for (c in vectors.cases) {
            assertEquals(c.name, c.rows.map { it.kind to it.tokens }, FilmTagPills.rows(c.formats, impliedOf(c)).map { it.kind.key to it.tokens })
        }
    }

    @Test
    fun everyCaseShowsTheSharedVectorsSlots() {
        for (c in vectors.cases) for (s in c.selections) {
            assertEquals("${c.name}, ${s.selected}", s.visible, c.formats.map { FilmTagPills.shows(it, s.selected.toSet(), impliedOf(c)) })
        }
    }

    @Test
    fun filteringDropsACinemaAndADayLeftWithNoSlot() {
        val days = listOf(
            day("2026-12-22", listOf(cinema("A", listOf(slot("12:00", "2D DUB"), slot("13:00", "3D NAP"))), cinema("B", listOf(slot("12:00", "2D NAP"))))),
            day("2026-12-23", listOf(cinema("A", listOf(slot("12:00", "2D NAP"))))),
        )
        val kept = FilmTagPills.filtered(days, setOf("3D"), "NAP")
        assertEquals(listOf("2026-12-22"), kept.map { it.date })
        assertEquals(listOf("A"), kept.single().cinemas.map { it.cinema })
        assertEquals(listOf("3D NAP"), kept.single().cinemas.single().showtimes.map { it.format })
        assertEquals(days, FilmTagPills.filtered(days, emptySet(), "NAP"))
    }
}
