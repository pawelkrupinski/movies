package pl.kinowo.ui.detail

import androidx.compose.runtime.CompositionLocalProvider
import androidx.compose.ui.test.junit4.createComposeRule
import androidx.compose.ui.test.onAllNodesWithText
import androidx.compose.ui.test.onNodeWithTag
import androidx.compose.ui.test.performClick
import org.junit.Assert.assertEquals
import org.junit.Rule
import org.junit.Test
import org.junit.runner.RunWith
import org.robolectric.RobolectricTestRunner
import org.robolectric.annotation.Config
import org.robolectric.annotation.GraphicsMode
import pl.kinowo.SystemClocks
import pl.kinowo.TestData.cinema
import pl.kinowo.TestData.day
import pl.kinowo.TestData.film
import pl.kinowo.TestData.slot
import pl.kinowo.model.Film
import pl.kinowo.ui.common.LocalClock

/**
 * Off-device (Robolectric) Compose test for the detail screen's tag pills
 * (`FilmTagPills`): a group per tag kind the showtimes vary in, and a tap
 * narrowing the showings to the slots carrying the tags pressed. The iOS
 * `FilmTagPillsUITests` and the web's PageJsBehaviourSpec drive the same shape.
 */
@RunWith(RobolectricTestRunner::class)
@Config(sdk = [34])
@GraphicsMode(GraphicsMode.Mode.NATIVE)
class DetailScreenTagPillsTest {

    @get:Rule
    val compose = createComposeRule()

    private val times = listOf("12:00", "13:00", "14:00", "15:00")

    private val tagged = film(
        "Avengers",
        listOf(day("2026-12-22", listOf(cinema("Kino", listOf(
            slot("12:00", "2D NAP"), slot("13:00", "2D DUB"), slot("14:00", "3D DUB"), slot("15:00", "3D NAP"),
        ))))),
    )

    private fun shown(): List<String> = times.filter { compose.onAllNodesWithText(it).fetchSemanticsNodes().isNotEmpty() }

    /** The detail screen as the app composes it: the showings read the clock `KinowoApp` provides. */
    private fun show(film: Film) = compose.setContent {
        CompositionLocalProvider(LocalClock provides SystemClocks.wall) { DetailScreen(film, details = null, onBack = {}) }
    }

    private fun press(token: String) = compose.onNodeWithTag(tagPillTag(token)).performClick()

    @Test
    fun pressingTagsKeepsOnlyTheSlotsCarryingThem() {
        show(tagged)
        for (token in listOf("2D", "3D", "DUB", "NAP")) compose.onNodeWithTag(tagPillTag(token)).assertExists()
        assertEquals(times, shown())

        press("3D")
        assertEquals(listOf("14:00", "15:00"), shown())
        press("DUB")
        assertEquals(listOf("14:00"), shown())
        press("NAP") // OR within a kind
        assertEquals(listOf("14:00", "15:00"), shown())

        press("3D"); press("DUB"); press("NAP")
        assertEquals(times, shown())
    }

    @Test
    fun showtimesThatDoNotVaryOfferNoPill() {
        val uniform = film("Diuna", listOf(day("2026-12-22", listOf(cinema("Kino", listOf(
            slot("12:00", "2D NAP"), slot("13:00", "2D NAP"),
        ))))))
        show(uniform)
        compose.onNodeWithTag(tagPillTag("2D")).assertDoesNotExist()
        compose.onNodeWithTag(tagPillTag("NAP")).assertDoesNotExist()
    }
}
