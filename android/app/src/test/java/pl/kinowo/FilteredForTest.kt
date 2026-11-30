package pl.kinowo

import org.junit.Assert.assertEquals
import org.junit.Assert.assertFalse
import org.junit.Assert.assertTrue
import org.junit.Test
import pl.kinowo.TestData.cinema
import pl.kinowo.TestData.day
import pl.kinowo.TestData.film
import pl.kinowo.TestData.slot
import pl.kinowo.TestData.warsawInstant
import pl.kinowo.filter.DateFilter
import pl.kinowo.filter.FormatFilter
import pl.kinowo.filter.filteredFor
import pl.kinowo.model.Film
import java.time.Instant

/** Format, clock and combined-axis cases of `filteredFor`; the filter and sort axes themselves are
 *  `film-listing.json`'s, read by [FilmListingTest]. */
class FilteredForTest {

    private val now: Instant = Instant.now()
    private val today: String = DateFilter.iso(now)
    private val tomorrow: String = DateFilter.iso(now.plusSeconds(86_400))

    private fun fixture(): List<Film> {
        val mandalorian = film("Mandalorian and Grogu", listOf(
            day(today, listOf(
                cinema("Helonki", listOf(slot("17:00"), slot("20:00", "3D NAP"))),
                cinema("Apollo", listOf(slot("19:30"))),
            )),
            day(tomorrow, listOf(
                cinema("Muza", listOf(slot("16:00"))),
            )),
        ))
        val title2 = film("Title2", listOf(
            day(today, listOf(
                cinema("Apollo", listOf(slot("18:00"))),
            )),
        ))
        val title3 = film("Title3", listOf(
            day(tomorrow, listOf(
                cinema("Helonki", listOf(slot("21:00"))),
            )),
        ))
        return listOf(mandalorian, title2, title3)
    }

    @Test
    fun tomorrowFilterUsesProvidedNowAtMidnightBoundary() {
        // A pinned clock at 23:50 today must still match tomorrow's date (date
        // matching is in Warsaw wall-clock, not UTC — guards a midnight/timezone
        // boundary regression).
        val fixedTomorrow = "2020-06-16"
        val lateNightNow = warsawInstant(2020, 6, 15, 23, 50)

        val films = listOf(
            film("A", listOf(day("2020-06-15", listOf(cinema("X", listOf(slot("18:00"))))))),
            film("B", listOf(day(fixedTomorrow, listOf(cinema("X", listOf(slot("19:00"))))))),
        )

        val filtered = films.filteredFor(
            date = DateFilter.Tomorrow, format = FormatFilter.EMPTY, query = "",
            hidden = emptySet(), now = lateNightNow,
        )
        assertEquals(listOf("B"), filtered.map { it.title })
        assertEquals(listOf(fixedTomorrow), filtered[0].showings.map { it.date })
    }

    @Test
    fun formatNarrowsShowtimesButKeepsFilmIfAnySlotRemains() {
        val f = FormatFilter(dimension = "3D")
        val result = fixture().filteredFor(
            date = DateFilter.Anytime, format = f, query = "",
            hidden = emptySet(), now = now,
        )
        assertEquals(listOf("Mandalorian and Grogu"), result.map { it.title })
        val mando = result[0]
        val todayDay = mando.showings.first { it.date == today }
        assertEquals(1, todayDay.cinemas.size)
        assertEquals("Helonki", todayDay.cinemas[0].cinema)
        assertEquals(listOf("20:00"), todayDay.cinemas[0].showtimes.map { it.time })
    }

    @Test
    fun combinedFiltersIntersect() {
        // Date=Today ∧ query="Mand" ∧ hidden={Title2} ∧ everything but Helonki
        // unticked: only Mandalorian survives, narrowed to its Helonki group today.
        val result = fixture().filteredFor(
            date = DateFilter.Today, format = FormatFilter.EMPTY, query = "Mand",
            hidden = setOf("Title2"), disabledCinemas = setOf("Apollo", "Muza"), now = now,
        )
        assertEquals(listOf("Mandalorian and Grogu"), result.map { it.title })
        val todayDay = result[0].showings[0]
        assertEquals(listOf("Helonki"), todayDay.cinemas.map { it.cinema })
    }

    @Test
    fun todayFilterUsesProvidedNowNotSystemClock() {
        val fixedToday = "2020-06-15"
        val fixedTomorrow = "2020-06-16"
        val pinnedNow = warsawInstant(2020, 6, 15, 12, 0)

        val films = listOf(
            film("A", listOf(day(fixedToday, listOf(cinema("X", listOf(slot("18:00"))))))),
            film("B", listOf(day(fixedTomorrow, listOf(cinema("X", listOf(slot("19:00"))))))),
        )

        val filtered = films.filteredFor(
            date = DateFilter.Today, format = FormatFilter.EMPTY, query = "",
            hidden = emptySet(), now = pinnedNow,
        )
        assertEquals(listOf("A"), filtered.map { it.title })
        assertEquals(listOf(fixedToday), filtered[0].showings.map { it.date })
    }





}
