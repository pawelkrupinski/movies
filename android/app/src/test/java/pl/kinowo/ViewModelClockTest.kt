package pl.kinowo

import kotlinx.coroutines.runBlocking
import org.junit.Assert.assertEquals
import org.junit.Rule
import org.junit.Test
import org.junit.runner.RunWith
import org.robolectric.RobolectricTestRunner
import org.robolectric.annotation.Config
import pl.kinowo.TestData.cinema
import pl.kinowo.TestData.day
import pl.kinowo.TestData.film
import pl.kinowo.TestData.slot
import pl.kinowo.filter.DateFilter
import pl.kinowo.data.JsonListCache
import pl.kinowo.data.RepertoireRepository
import pl.kinowo.model.Film
import pl.kinowo.model.today
import java.time.Clock
import java.time.Instant
import java.time.ZoneId

/** The ViewModel reads the clock it is given, as its screens draw: every date and "is it past" decision
 *  below follows the injected clock, across Warsaw's midnight, never the system's. */
@RunWith(RobolectricTestRunner::class)
@Config(sdk = [34])
class ViewModelClockTest {

    @get:Rule
    val harness = KinowoViewModelHarness()

    private val warsaw = ZoneId.of("Europe/Warsaw")
    private fun clockAt(instant: String): Clock = Clock.fixed(Instant.parse(instant), warsaw)

    private val films = listOf(
        film("June 8", listOf(day("2026-06-08", listOf(cinema("C", listOf(slot("23:50"))))))),
        film("June 9", listOf(day("2026-06-09", listOf(cinema("C", listOf(slot("12:00"))))))),
    )

    private fun titlesToday(clock: Clock) =
        harness.viewModel(clock = clock).filmsFor(DateFilter.Today, films, emptySet()).map { it.title }

    private fun loadedRepository(): RepertoireRepository =
        RepertoireRepository(StaticRepertoireApi(films), JsonListCache(harness.context.cacheDir, "vm_clock", Film.serializer()))
            .also { runBlocking { it.reload("poznan", Instant.parse("2026-06-08T21:55:00Z")) } }

    @Test
    fun todayFollowsTheInjectedClockAcrossMidnight() {
        assertEquals(listOf("June 8"), titlesToday(clockAt("2026-06-08T21:30:00Z")))   // 23:30 in Warsaw
        assertEquals(listOf("June 9"), titlesToday(clockAt("2026-06-08T22:30:00Z")))   // 00:30 next day in Warsaw
    }

    @Test
    fun outsideDaysAreMeasuredOnTheInjectedClock() {
        val vm = harness.viewModel(clock = clockAt("2026-06-08T22:30:00Z"))
        vm.search = "s"
        val outside = vm.outsideDays(DateFilter.Anytime)!!
        assertEquals("June 9 is the search's own day, June 8 was brought in", listOf(true, false),
            listOf(outside("2026-06-08"), outside("2026-06-09")))
    }

    private fun titlesAfterStart(clock: Clock): List<String> {
        val vm = harness.viewModel(clock = clock, repository = loadedRepository())
        vm.start()
        return vm.films.value.map { it.title }
    }

    @Test
    fun startPrunesShowingsAgainstTheInjectedClock() {
        assertEquals("23:55: the 23:50 slot is inside its 30-minute grace", listOf("June 8", "June 9"),
            titlesAfterStart(clockAt("2026-06-08T21:55:00Z")))
        assertEquals("00:30 next day: it is past it", listOf("June 9"), titlesAfterStart(clockAt("2026-06-08T22:30:00Z")))
    }

    @Test
    fun clockTodayIsTheDateInTheClocksZone() {
        assertEquals("2026-06-08", clockAt("2026-06-08T21:59:59Z").today().toString())
        assertEquals("2026-06-09", clockAt("2026-06-08T22:00:00Z").today().toString())
    }
}
