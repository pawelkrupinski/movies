package pl.kinowo.ui.list

import pl.kinowo.ui.common.LocalClock
import pl.kinowo.SystemClocks
import androidx.compose.runtime.CompositionLocalProvider
import pl.kinowo.KinowoViewModelHarness
import pl.kinowo.StaticRepertoireApi
import androidx.compose.ui.test.junit4.createComposeRule
import androidx.compose.ui.test.onAllNodesWithText
import kotlinx.coroutines.runBlocking
import java.time.Instant
import org.junit.Assert.assertTrue
import org.junit.Rule
import org.junit.Test
import org.junit.runner.RunWith
import org.robolectric.RobolectricTestRunner
import org.robolectric.annotation.Config
import org.robolectric.annotation.GraphicsMode
import pl.kinowo.data.JsonListCache
import pl.kinowo.data.RepertoireRepository
import pl.kinowo.data.UserPreferences
import pl.kinowo.model.CinemaShowings
import pl.kinowo.model.DayShowings
import pl.kinowo.model.Film
import pl.kinowo.model.Showtime
import pl.kinowo.ui.KinowoViewModel
import pl.kinowo.ui.theme.KinowoTheme
import java.time.LocalDate
import java.time.ZoneId
import java.time.format.DateTimeFormatter

/**
 * The per-card cinema label is shown on the main listing even when only one
 * cinema is in view. Seeds a SINGLE-cinema repertoire ("Kino Muza") into the
 * real [ListScreen] and asserts the label renders — exactly the case the old
 * `distinctCinemaCount(visible) > 1` gate suppressed, so it fails before the
 * change (the label `Text` was never composed) and passes after.
 */
@RunWith(RobolectricTestRunner::class)
@Config(sdk = [34], qualifiers = "pl")
@GraphicsMode(GraphicsMode.Mode.NATIVE)
class CinemaLabelAlwaysShownTest {

    @get:Rule
    val compose = createComposeRule()

    private val cinema = "Kino Testowe Solo"

    @get:Rule
    val harness = KinowoViewModelHarness()

    private fun seedViewModel(): KinowoViewModel {
        val context = harness.context
        val prefs = UserPreferences(context)
        val zone = ZoneId.of("Europe/Warsaw")
        val today = LocalDate.now(zone).format(DateTimeFormatter.ISO_DATE)
        // A single film, at a SINGLE cinema, late enough to survive past-pruning.
        val all = listOf(
            Film(
                title = "Solo Film",
                posterURL = "https://x/0.jpg",
                showings = listOf(
                    DayShowings(today, "label", listOf(
                        CinemaShowings(cinema, showtimes = listOf(Showtime("23:59"))),
                    )),
                ),
            ),
        )
        val repository = RepertoireRepository(StaticRepertoireApi(all), JsonListCache(context.cacheDir, "rep_label", Film.serializer()))
        runBlocking { repository.reload("warszawa", Instant.now()) }
        return harness.viewModel(prefs = prefs, repository = repository)
    }

    @Test
    fun cinemaLabelIsShownForASingleCinemaListing() {
        compose.setContent { KinowoTheme { CompositionLocalProvider(LocalClock provides SystemClocks.wall) { ListScreen(seedViewModel(), onOpenFilm = {}) }} }
        compose.waitForIdle()

        // The label `Text(cg.cinema)` is only composed when `showCinemaHeaders`
        // is true; a single-cinema listing used to suppress it (zero nodes).
        assertTrue(
            "The cinema label was not rendered for a single-cinema listing",
            compose.onAllNodesWithText(cinema).fetchSemanticsNodes().isNotEmpty(),
        )
    }
}
