package pl.kinowo.filter

import org.junit.Assert.assertEquals
import org.junit.Assert.assertFalse
import org.junit.Assert.assertTrue
import kotlinx.serialization.Serializable
import org.junit.Test
import pl.kinowo.contracts.SharedVectors
import pl.kinowo.model.CinemaArea
import pl.kinowo.model.CinemaCatalog

/**
 * The Filtry sheet's "Kina" section, as pure data. Since the top-bar cinema bars
 * were retired there is ONE cinema filter axis — the `disabledCinemas` exclusion
 * set — rendered as a flat checkbox list on a flat city and as area groups on a
 * split city. Parallel to iOS `CinemaFilterSectionTests`.
 */
class CinemaFilterSectionTest {

    // The shared vectors: `test/resources/cinema-filter-section.json`, which iOS's
    // CinemaFilterSectionTests and the web's Filtry cinema panel read too: the same boxes read
    // ticked, and a toggle leaves the same excluded set (other cities' entries untouched).

    @Serializable
    private data class Vectors(val catalogs: Map<String, Catalog>, val checks: List<Check>, val toggles: List<Toggle>) {
        @Serializable
        data class Area(val name: String, val slug: String, val cinemas: List<String>)

        @Serializable
        data class Catalog(val cinemas: List<String>, val areas: List<Area>) {
            val value: CinemaCatalog
                get() = CinemaCatalog(cinemas, areas.map { CinemaArea(it.name, it.slug, it.cinemas) })
        }

        @Serializable
        data class Check(
            val name: String, val catalog: String, val disabled: List<String>,
            val all: String, val enabledCount: Int,
            val cinemas: Map<String, String> = emptyMap(), val areas: Map<String, String> = emptyMap(),
        )

        @Serializable
        data class Toggle(
            val name: String, val catalog: String, val disabled: List<String>,
            val op: String, val target: String? = null, val enabled: Boolean, val result: List<String>,
        )
    }

    private val vectors = SharedVectors.load("cinema-filter-section.json", Vectors.serializer())

    private fun check(name: String) = CinemaCheck.valueOf(name.uppercase())

    @Test
    fun `flat city exposes every cinema and no areas`() {
        val section = CinemaFilterSection(vectors.catalogs.getValue("flat").value, emptySet())
        assertFalse(section.isSplit)
        assertEquals(3, section.cityCinemas.size)
        assertTrue(section.catalog.areas.isEmpty())
    }

    @Test
    fun `split city groups the same universe into areas`() {
        val section = CinemaFilterSection(vectors.catalogs.getValue("split").value, emptySet())
        assertTrue(section.isSplit)
        assertEquals(
            section.cityCinemas.toSet(),
            section.catalog.areas.flatMap { it.cinemas }.toSet(),
        )
    }

    @Test
    fun everyCheckOfTheSharedVectors() {
        assertTrue(vectors.checks.isNotEmpty())
        for (c in vectors.checks) {
            val catalog = vectors.catalogs.getValue(c.catalog).value
            val section = CinemaFilterSection(catalog, c.disabled.toSet())
            assertEquals("${c.name}: all", check(c.all), section.allCheck)
            assertEquals("${c.name}: enabledCount", c.enabledCount, section.enabledCount)
            for ((cinema, state) in c.cinemas) assertEquals("${c.name}: $cinema", check(state), section.checkOfCinema(cinema))
            for ((slug, state) in c.areas) {
                assertEquals("${c.name}: area $slug", check(state), section.checkOfArea(catalog.areas.first { it.slug == slug }))
            }
        }
    }

    @Test
    fun everyToggleOfTheSharedVectors() {
        assertTrue(vectors.toggles.isNotEmpty())
        for (t in vectors.toggles) {
            val catalog = vectors.catalogs.getValue(t.catalog).value
            val section = CinemaFilterSection(catalog, t.disabled.toSet())
            val result = when (t.op) {
                "cinema" -> section.settingCinema(t.target!!, t.enabled.asCinemaToggle())
                "area" -> section.settingArea(catalog.areas.first { it.slug == t.target }, t.enabled.asCinemaToggle())
                else -> section.settingAll(t.enabled.asCinemaToggle())
            }
            assertEquals(t.name, t.result.toSet(), result)
        }
    }
}
