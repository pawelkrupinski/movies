package pl.kinowo.ui.list

import pl.kinowo.ui.common.LocalClock
import pl.kinowo.SystemClocks
import androidx.compose.runtime.CompositionLocalProvider
import pl.kinowo.RecreationProofComposeRule
import android.content.Context
import androidx.compose.ui.geometry.Offset
import androidx.compose.ui.semantics.SemanticsNode
import androidx.compose.ui.semantics.SemanticsProperties
import androidx.compose.ui.semantics.getOrNull
import androidx.compose.ui.test.hasTestTag
import androidx.compose.ui.test.onRoot
import androidx.compose.ui.test.performTouchInput
import androidx.test.core.app.ApplicationProvider
import androidx.test.ext.junit.runners.AndroidJUnit4
import java.time.LocalDate
import java.time.ZoneId
import java.time.format.DateTimeFormatter
import kotlinx.coroutines.runBlocking
import org.junit.Assert.assertEquals
import org.junit.Assert.assertTrue
import org.junit.Rule
import org.junit.Test
import org.junit.runner.RunWith
import pl.kinowo.data.JsonListCache
import pl.kinowo.data.RepertoireRepository
import pl.kinowo.model.CinemaShowings
import pl.kinowo.model.DayShowings
import pl.kinowo.model.Film
import pl.kinowo.model.Showtime
import pl.kinowo.StaticRepertoireApi
import pl.kinowo.testKinowoViewModel
import pl.kinowo.ui.KinowoViewModel
import pl.kinowo.ui.theme.KinowoTheme

/**
 * On-device test against the REAL [ListScreen] + a seeded view-model: a day-swipe
 * lands the new day where the user was (the carousel mirror) and then rolls up to
 * the top — so once it SETTLES, the new day is at the top, whether you swiped from
 * the top or scrolled down. Data is Poznań-like (today 40 films, tomorrow a
 * shorter overlapping day). We read the topmost on-screen card's title + Y; "F-0"
 * at the content-top band means tomorrow's first film is at the top once settled.
 *
 * Real touch + LazyGrid scroll restoration only happen on a device, so this can't
 * live in the Robolectric suite. Run with `./gradlew app:connectedDebugAndroidTest`.
 */
@RunWith(AndroidJUnit4::class)
class DayScrollOnSwipeTest {

    @get:Rule
    val compose = RecreationProofComposeRule()

    private fun seedViewModel(): KinowoViewModel {
        val context = ApplicationProvider.getApplicationContext<Context>()
        val zone = ZoneId.of("Europe/Warsaw")
        val today = LocalDate.now(zone).format(DateTimeFormatter.ISO_DATE)
        val tomorrow = LocalDate.now(zone).plusDays(1).format(DateTimeFormatter.ISO_DATE)
        fun cs(time: String) = listOf(CinemaShowings("Multikino", showtimes = listOf(Showtime(time))))
        // Today: 40 films. Tomorrow: only the first TomorrowFilms (7) of them, under
        // the same keys (a much shorter day, as in Poznań). Times increment so today
        // sorts F-0..F-39, tomorrow F-0..F-6.
        val all = (0 until 40).map { i ->
            val showings = buildList {
                add(DayShowings(today, "label", cs("08:%02d".format(i))))
                if (i < TomorrowFilms) add(DayShowings(tomorrow, "label", cs("08:%02d".format(i))))
            }
            Film(title = "F-$i", posterURL = "https://x/$i.jpg", showings = showings)
        }
        val repository = RepertoireRepository(StaticRepertoireApi(all), JsonListCache(context.cacheDir, "rep_probe", Film.serializer()))
        runBlocking { repository.reload("warszawa", SystemClocks.wall.instant()) }
        return testKinowoViewModel(context, repository)
    }

    private fun screenW() = compose.activity.resources.displayMetrics.widthPixels.toFloat()
    private fun screenH() = compose.activity.resources.displayMetrics.heightPixels.toFloat()

    /** Topmost on-screen centre card as "title@topY" — topY is its boundsInRoot.top
     *  (negative = scrolled up off the grid's content edge). */
    private fun topCentreFilm(): String? {
        val node = onScreenCards().minByOrNull { it.boundsInRoot.top } ?: return null
        return "${titleOf(node)}@${node.boundsInRoot.top.toInt()}"
    }

    /** Film cards inside the screen — the carousel may keep a neighbouring day composed
     *  beside it, off-screen. */
    private fun onScreenCards(): List<SemanticsNode> {
        val w = screenW()
        return compose.onAllNodes(hasTestTag(FilmCardTestTag))
            .fetchSemanticsNodes()
            .filter { val b = it.boundsInRoot; b.left >= -1f && b.left < w && b.bottom > 0f && b.top < screenH() }
    }

    private fun titleOf(node: SemanticsNode): String? =
        node.config.getOrNull(SemanticsProperties.Text)?.firstOrNull()?.text

    private fun scrollCentreDown(times: Int) {
        repeat(times) {
            compose.onRoot().performTouchInput {
                val x = screenW() / 2f
                down(Offset(x, screenH() * 0.62f))
                moveTo(Offset(x, screenH() * 0.45f))
                moveTo(Offset(x, screenH() * 0.25f))
                up()
            }
            compose.waitForIdle()
        }
    }

    private fun swipeToNextDay() {
        compose.onRoot().performTouchInput {
            val y = screenH() * 0.42f
            down(Offset(screenW() * 0.92f, y))
            moveTo(Offset(screenW() * 0.5f, y))
            moveTo(Offset(screenW() * 0.08f, y))
            up()
        }
        compose.waitForIdle()
    }

    private fun mountSeeded() {
        val viewModel = seedViewModel()
        compose.setContent { KinowoTheme { CompositionLocalProvider(LocalClock provides viewModel.clock) { ListScreen(viewModel, onOpenFilm = {}) } } }
        // Idle is not loaded: on a cold emulator the grid can still be empty when the
        // first frame settles, and a swipe over an empty grid moves nothing.
        compose.waitUntil(SettleTimeoutMs) { topCentreFilm() != null }
    }

    /** The grid's content-top Y (where a film at the exact top sits). A card whose
     *  top is at this Y is at the top; a smaller Y means it's scrolled up off it. */
    private val contentTopBand = 150..240

    /** A film only today shows (F-7..F-39): on screen means the swipe has not left today,
     *  whose first film is ALSO F-0 — the top card alone cannot tell the days apart. */
    private fun todayOnlyOnScreen(): List<String> =
        onScreenCards().mapNotNull(::titleOf).filter { (it.removePrefix("F-").toIntOrNull() ?: 0) >= TomorrowFilms }

    private fun isAtTopOfTomorrow(top: String): Boolean =
        top.substringBeforeLast('@') == "F-0" &&
            top.substringAfterLast('@').toIntOrNull()?.let { it in contentTopBand } == true &&
            todayOnlyOnScreen().isEmpty()

    /** Waits for the swipe to SETTLE on the state asserted, not for the first idle frame:
     *  the land-then-roll-to-top is an animation whose length the emulator's speed sets.
     *  A timeout falls through to the assertions, which name what the screen shows. */
    private fun assertAtTopOfTomorrow(label: String) {
        runCatching { compose.waitUntil(SettleTimeoutMs) { topCentreFilm()?.let(::isAtTopOfTomorrow) == true } }
        val top = topCentreFilm() ?: error("$label: no centre film found")
        val (title, y) = top.substringBeforeLast('@') to top.substringAfterLast('@').toInt()
        // Tomorrow's earliest film is F-0 (08:00). At the top it's the first card,
        // sitting at the content-top band — not a later film, and not scrolled up.
        assertEquals("$label: should land on tomorrow's first film", "F-0", title)
        assertTrue("$label: top card must sit at the content top (y=$y, got '$top')", y in contentTopBand)
        assertEquals("$label: today-only films still on screen — the swipe never left today", emptyList<String>(), todayOnlyOnScreen())
    }

    @Test
    fun swipeFromTheTopLandsAtTheTop() {
        mountSeeded()
        swipeToNextDay()
        assertAtTopOfTomorrow("at-top → swipe")
    }

    @Test
    fun swipeWhileScrolledDownLandsAtTheTopOfTheNewDay() {
        // Scrolled down on today, swipe to tomorrow: the new day lands where you
        // were (mirror) and then rolls to the top, so once settled it's at the top
        // — not stranded mid-list on the previous day's scroll.
        mountSeeded()
        scrollCentreDown(3)
        swipeToNextDay()
        assertAtTopOfTomorrow("scrolled → swipe")
    }

    private companion object {
        const val SettleTimeoutMs = 10_000L
        const val TomorrowFilms = 7
    }
}
