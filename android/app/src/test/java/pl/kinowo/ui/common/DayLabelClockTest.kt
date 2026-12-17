package pl.kinowo.ui.common

import androidx.compose.foundation.layout.Box
import androidx.compose.foundation.layout.width
import androidx.compose.runtime.CompositionLocalProvider
import androidx.compose.ui.Modifier
import androidx.compose.ui.test.junit4.createComposeRule
import androidx.compose.ui.test.onNodeWithText
import androidx.compose.ui.unit.dp
import org.junit.Rule
import org.junit.Test
import org.junit.runner.RunWith
import org.robolectric.RobolectricTestRunner
import org.robolectric.annotation.Config
import org.robolectric.annotation.GraphicsMode
import pl.kinowo.TestData
import pl.kinowo.model.DateLabel
import pl.kinowo.ui.theme.KinowoTheme
import java.time.Clock
import java.time.Instant
import java.time.ZoneId
import java.util.Locale

/** A day label spells the year out unless it is the clock's: the year comes from the injected [LocalClock],
 *  so New Year's midnight in Warsaw flips it, whatever the system's clock says. */
@RunWith(RobolectricTestRunner::class)
@Config(sdk = [34], qualifiers = "xhdpi")
@GraphicsMode(GraphicsMode.Mode.NATIVE)
class DayLabelClockTest {

    @get:Rule
    val compose = createComposeRule()

    private val film = TestData.oneDayFilm("2026-12-31", "Kino", listOf(TestData.slot("12:55", "2D")))

    private fun render(clock: Clock) = compose.setContent {
        KinowoTheme {
            CompositionLocalProvider(LocalClock provides clock) {
                Box(Modifier.width(360.dp)) { Showings(film = film, showCinemaHeaders = false) }
            }
        }
    }

    private fun clockAt(instant: String) = Clock.fixed(Instant.parse(instant), ZoneId.of("Europe/Warsaw"))

    private fun label(currentYear: Int) = DateLabel.format("2026-12-31", Locale.getDefault(), currentYear).uppercase()

    @Test
    fun theYearIsLeftOutInTheClocksYear() {
        render(clockAt("2026-12-31T22:30:00Z"))   // 23:30 on Dec 31 in Warsaw: still 2026
        compose.onNodeWithText(label(2026), useUnmergedTree = true).assertExists()
    }

    @Test
    fun theYearIsSpelledOutOnceTheClocksYearMovesOn() {
        render(clockAt("2026-12-31T23:30:00Z"))   // 00:30 on Jan 1 in Warsaw: 2027
        compose.onNodeWithText(label(2027), useUnmergedTree = true).assertExists()
    }
}
