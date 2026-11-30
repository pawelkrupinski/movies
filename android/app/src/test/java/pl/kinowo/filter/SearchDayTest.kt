package pl.kinowo.filter

import kotlinx.serialization.Serializable
import kotlinx.serialization.json.Json
import org.junit.Assert.assertEquals
import org.junit.Assert.assertFalse
import org.junit.Assert.assertNull
import org.junit.Assert.assertTrue
import org.junit.Test
import java.io.File
import java.time.Instant
import java.time.ZoneId

/** A search looks through every day: the first letter moves the listing to "All" and remembers
 *  the day it was on; clearing goes back there, unless a day was picked while it ran. */
class SearchDayTest {

    // The state machine: `test/resources/search-day-transitions.json`, which iOS's SearchDayTests
    // reads too, so the two apps move the listing alike, step by step.

    @Serializable
    private data class Vectors(val cases: List<Case>) {
        @Serializable
        data class Case(val name: String, val steps: List<Step>)

        @Serializable
        data class Step(
            val query: String? = null,
            val showing: String? = null,
            val pick: Boolean? = null,
            val moveTo: String? = null,
            val outsideOf: String? = null,
        )
    }

    private fun day(name: String?): DateFilter? = when (name) {
        "anytime" -> DateFilter.Anytime
        "today" -> DateFilter.Today
        "tomorrow" -> DateFilter.Tomorrow
        "week" -> DateFilter.Week
        else -> null
    }

    /** Gradle runs unit tests from the module dir (`android/app`); walk up to the repo root. */
    private fun vectors(): Vectors {
        val start = File(System.getProperty("user.dir") ?: ".").absoluteFile
        val file = generateSequence(start) { it.parentFile }
            .map { it.resolve("test/resources/search-day-transitions.json") }
            .firstOrNull { it.isFile }
            ?: error("test/resources/search-day-transitions.json not found above $start")
        return Json { ignoreUnknownKeys = true }.decodeFromString(Vectors.serializer(), file.readText())
    }

    @Test
    fun everyCaseOfTheSharedVectors() {
        val v = vectors()
        assertTrue(v.cases.isNotEmpty())
        for (case in v.cases) {
            var searchDay = SearchDay()
            case.steps.forEachIndexed { i, step ->
                val label = "${case.name}, step $i"
                if (step.pick == true) {
                    searchDay = searchDay.dayPicked()
                } else {
                    val change = searchDay.queryChanged(step.query ?: "", showing = day(step.showing) ?: DateFilter.Anytime)
                    assertEquals(label, day(step.moveTo), change.moveTo)
                    searchDay = change.next
                }
                assertEquals(label, day(step.outsideOf), searchDay.outsideOf)
            }
        }
    }

    @Test
    fun `the days outside the searched-from day are drawn lighter, only while the listing shows every day`() {
        val zone = ZoneId.of("Europe/Warsaw")
        val now = Instant.parse("2026-06-08T10:00:00Z")
        val searching = SearchDay().queryChanged("a", showing = DateFilter.Today).next
        val outside = searching.outsideDays(DateFilter.Anytime, now, zone)!!
        assertFalse(outside("2026-06-08"))
        assertTrue(outside("2026-06-09"))
        assertNull("a page of one day draws nothing lighter", searching.outsideDays(DateFilter.Tomorrow, now, zone))
        assertNull(SearchDay().outsideDays(DateFilter.Anytime, now, zone))
    }
}
