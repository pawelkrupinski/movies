package pl.kinowo

import kotlinx.serialization.Serializable
import org.junit.Assert.assertEquals
import org.junit.Assert.assertTrue
import org.junit.Test
import pl.kinowo.contracts.SharedVectors
import pl.kinowo.TestData.cinema
import pl.kinowo.TestData.day
import pl.kinowo.TestData.film
import pl.kinowo.TestData.slot
import pl.kinowo.filter.CinemaSection
import pl.kinowo.filter.groupedByCinema
import pl.kinowo.model.Film

class GroupedByCinemaTest {

    @Serializable
    private data class Row(val date: String, val cinema: String, val times: List<String>)

    @Serializable
    private data class Entry(val title: String, val showings: List<Row>)

    @Serializable
    private data class Section(val cinema: String, val films: List<Entry>)

    @Serializable
    private data class Vectors(val cases: List<Case>) {
        @Serializable
        data class Case(val name: String, val films: List<Entry>, val expect: List<Section>)
    }

    private fun buildFilm(entry: Entry): Film {
        val days = entry.showings.groupBy { it.date }.map { (date, rows) ->
            day(date, rows.map { row -> cinema(row.cinema, row.times.map { slot(it) }) })
        }
        return film(entry.title, days)
    }

    private fun entry(film: Film) = Entry(film.title, film.showings.flatMap { day ->
        day.cinemas.map { group -> Row(day.date, group.cinema, group.showtimes.map { it.time }) }
    })

    // `test/resources/cinema-grouping.json`, which iOS's GroupedByCinemaTests reads too
    // (the web renders no whole-listing by-cinema view).
    @Test
    fun everyCaseOfTheSharedVectors() {
        val v = SharedVectors.load("cinema-grouping.json", Vectors.serializer())
        assertTrue(v.cases.isNotEmpty())
        for (case in v.cases) {
            val sections = case.films.map { buildFilm(it) }.groupedByCinema().map { Section(it.cinema, it.films.map { f -> entry(f) }) }
            assertEquals(case.name, case.expect, sections)
        }
    }

    @Test
    fun pillNameShortensCinemasBeyondPoznan() {
        // The full pill map (mirrors web Cinema.pillMap) now shortens cinemas
        // outside the original Poznań ten instead of falling back to the name.
        assertEquals("Wroclavia", CinemaSection.pillName("Cinema City Wroclavia"))
        assertEquals("Złote Tarasy", CinemaSection.pillName("Multikino Złote Tarasy"))
        assertEquals("Zorza", CinemaSection.pillName("Kino Zorza"))
    }

    @Test
    fun pillNameFallsBackToFullNameWhenUnmapped() {
        assertEquals("Some New Kino", CinemaSection.pillName("Some New Kino"))
    }
}
