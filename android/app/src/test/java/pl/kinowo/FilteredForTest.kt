package pl.kinowo

import org.junit.Assert.assertEquals
import org.junit.Test
import pl.kinowo.TestData.cinema
import pl.kinowo.TestData.day
import pl.kinowo.TestData.film
import pl.kinowo.TestData.slot
import pl.kinowo.TestData.warsawInstant
import pl.kinowo.filter.DateFilter
import pl.kinowo.filter.FilterAxes
import pl.kinowo.filter.FormatFilter
import pl.kinowo.filter.ListingMoment
import pl.kinowo.filter.Suppressions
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

    /** Film "A" showing at 18:00 on [aDate], film "B" at 19:00 on [bDate]. */
    private fun filmsOn(aDate: String, bDate: String): List<Film> = listOf(
        film("A", listOf(day(aDate, listOf(cinema("X", listOf(slot("18:00"))))))),
        film("B", listOf(day(bDate, listOf(cinema("X", listOf(slot("19:00"))))))),
    )

    private fun List<Film>.filteredAt(date: DateFilter, at: Instant): List<Film> =
        filteredFor(date, FilterAxes(), Suppressions(), ListingMoment(at))

    @Test
    fun tomorrowFilterUsesProvidedNowAtMidnightBoundary() {
        // A pinned clock at 23:50 today must still match tomorrow's date (date
        // matching is in Warsaw wall-clock, not UTC — guards a midnight/timezone
        // boundary regression).
        val fixedTomorrow = "2020-06-16"
        val lateNightNow = warsawInstant(2020, 6, 15, 23, 50)

        val filtered = filmsOn("2020-06-15", fixedTomorrow).filteredAt(DateFilter.Tomorrow, lateNightNow)
        assertEquals(listOf("B"), filtered.map { it.title })
        assertEquals(listOf(fixedTomorrow), filtered[0].showings.map { it.date })
    }

    @Test
    fun formatNarrowsShowtimesButKeepsFilmIfAnySlotRemains() {
        val f = FormatFilter(dimension = "3D")
        val result = fixture().filteredFor(
            DateFilter.Anytime, FilterAxes(format = f), Suppressions(), ListingMoment(now),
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
            DateFilter.Today, FilterAxes(query = "Mand"),
            Suppressions(hiddenFilms = setOf("Title2"), disabledCinemas = setOf("Apollo", "Muza")), ListingMoment(now),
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

        val filtered = filmsOn(fixedToday, fixedTomorrow).filteredAt(DateFilter.Today, pinnedNow)
        assertEquals(listOf("A"), filtered.map { it.title })
        assertEquals(listOf(fixedToday), filtered[0].showings.map { it.date })
    }





}
