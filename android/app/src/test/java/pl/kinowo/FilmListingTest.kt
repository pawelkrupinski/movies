package pl.kinowo

import kotlinx.serialization.Serializable
import org.junit.Assert.assertEquals
import org.junit.Assert.assertTrue
import org.junit.Test
import pl.kinowo.TestData.cinema
import pl.kinowo.TestData.day
import pl.kinowo.TestData.film
import pl.kinowo.TestData.slot
import pl.kinowo.contracts.SharedVectors
import pl.kinowo.filter.DateFilter
import pl.kinowo.filter.FilterAxes
import pl.kinowo.filter.FormatFilter
import pl.kinowo.filter.ListingMoment
import pl.kinowo.filter.SortOption
import pl.kinowo.filter.Suppressions
import pl.kinowo.filter.filteredFor
import pl.kinowo.filter.sortedFor
import pl.kinowo.model.Film
import pl.kinowo.model.Ratings
import java.time.Instant
import java.time.ZoneId

/**
 * The listing's filter and sort (`filteredFor`, `sortedFor`, mirroring the web's `applyFilters` and
 * `compareCards`), held to `test/resources/film-listing.json`, which iOS's FilteredForTests and the
 * web's page and server specs read too: every case through the production pipeline as
 * `KinowoViewModel.filmsFor` runs it, `filteredFor(...).sortedFor(sort)`.
 */
class FilmListingTest {

    @Serializable
    private data class Vectors(val now: String, val zone: String, val cases: List<Case>) {
        @Serializable
        data class Row(val date: String, val cinema: String, val times: List<String>)

        @Serializable
        data class Entry(
            val title: String,
            val showings: List<Row>,
            val ratings: Ratings = Ratings.EMPTY,
            val weighted: Double? = null,
            val countries: List<String> = emptyList(),
            val genres: List<String> = emptyList(),
            val directors: List<String> = emptyList(),
            val cast: List<String> = emptyList(),
            val searchTitles: List<String> = emptyList(),
        )

        @Serializable
        data class Setting(
            val date: String = "anytime",
            val fromHour: Int = -1,
            val query: String = "",
            val hidden: Set<String> = emptySet(),
            val disabledCinemas: Set<String> = emptySet(),
            val excludedCountries: Set<String> = emptySet(),
            val excludedGenres: Set<String> = emptySet(),
            val excludedDirectors: Set<String> = emptySet(),
            val excludedCast: Set<String> = emptySet(),
            val sort: String = "earliest",
        )

        @Serializable
        data class Expected(val title: String, val slots: List<String>? = null)

        @Serializable
        data class Case(val name: String, val axis: String, val filter: Setting, val films: List<Entry>, val expect: List<Expected>)
    }

    private val vectors = SharedVectors.load("film-listing.json", Vectors.serializer())

    private fun Vectors.Entry.toFilm(): Film = film(
        title,
        showings.groupBy { it.date }.map { (date, rows) ->
            day(date, rows.groupBy { it.cinema }.map { (name, same) -> cinema(name, same.flatMap { it.times }.map { slot(it) }) })
        },
        countries = countries, genres = genres, directors = directors, cast = cast, ratings = ratings,
    ).copy(searchTitles = searchTitles)

    private fun dateFilter(name: String): DateFilter = when (name) {
        "anytime" -> DateFilter.Anytime
        "today" -> DateFilter.Today
        "tomorrow" -> DateFilter.Tomorrow
        "week" -> DateFilter.Week
        else -> DateFilter.Specific(name)
    }

    private fun slots(film: Film): List<String> =
        film.showings.flatMap { d -> d.cinemas.flatMap { c -> c.showtimes.map { "${d.date}|${c.cinema}|${it.time}" } } }

    @Test
    fun everyCaseOfTheSharedVectors() {
        assertTrue(vectors.cases.isNotEmpty())
        for (case in vectors.cases) {
            val s = case.filter
            val listing = case.films.map { it.toFilm() }
                .filteredFor(
                    dateFilter(s.date),
                    FilterAxes(
                        format = FormatFilter(fromHour = s.fromHour), query = s.query, excludedCountries = s.excludedCountries,
                        excludedGenres = s.excludedGenres, excludedDirectors = s.excludedDirectors, excludedCast = s.excludedCast,
                    ),
                    Suppressions(s.hidden, s.disabledCinemas),
                    ListingMoment(Instant.parse(vectors.now), ZoneId.of(vectors.zone)),
                )
                .sortedFor(SortOption.valueOf(s.sort.uppercase()))
            assertEquals(case.name, case.expect.map { it.title }, listing.map { it.title })
            for ((expected, shown) in case.expect.zip(listing)) {
                expected.slots?.let { assertEquals("${case.name}: ${expected.title}", it, slots(shown)) }
            }
        }
    }

    @Test
    fun theWeightedRatingIsTheMeanOfThePresentScoresOnATenScale() {
        val weighted = vectors.cases.flatMap { it.films }.filter { it.weighted != null }
        assertTrue(weighted.isNotEmpty())
        for (entry in weighted) assertEquals(entry.title, entry.weighted!!, entry.ratings.weighted, 0.0001)
    }
}
