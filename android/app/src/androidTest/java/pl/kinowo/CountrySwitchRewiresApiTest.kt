package pl.kinowo

import android.content.Context
import androidx.test.core.app.ActivityScenario
import androidx.test.core.app.ApplicationProvider
import androidx.test.ext.junit.runners.AndroidJUnit4
import kotlinx.coroutines.runBlocking
import org.junit.Assert.assertNotSame
import org.junit.Before
import org.junit.Rule
import org.junit.Test
import org.junit.runner.RunWith
import pl.kinowo.data.FreshUserPreferences
import pl.kinowo.data.UserPreferences
import pl.kinowo.ui.KinowoViewModel

/**
 * On-device regression for the in-session country switch. Each country is its
 * own web deployment ([pl.kinowo.model.Country.baseUrl]); [MainActivity] bakes
 * that base URL into the [pl.kinowo.net.KinowoApi] it wires in the
 * `by viewModels { … }` factory. Switching country persists the new code and
 * calls `recreate()`.
 *
 * The bug: `recreate()` RETAINS the ViewModel (exactly like a configuration
 * change), so the factory never re-ran and the retained KinowoApi kept the OLD
 * country's base URL — the UI flipped to the new locale while repertoire
 * requests still hit the previous deployment (a UK city fetched from the PL
 * backend returns an empty 200, rendering as "no showings"). The fix clears the
 * ViewModelStore before `recreate()` so the graph re-wires at the new base URL.
 *
 * We can't read the private base URL, but we can observe the mechanism: after a
 * country change the activity must hold a DIFFERENT [KinowoViewModel] instance
 * (the old one, with the stale KinowoApi, was dropped). Before the fix the
 * retained instance is reused (same reference) and this fails; after it, a fresh
 * instance is built and it passes.
 *
 * Run with `./gradlew app:connectedDebugAndroidTest --tests
 * pl.kinowo.CountrySwitchRewiresApiTest` (or via `android/scripts/devtest.sh`).
 */
@RunWith(AndroidJUnit4::class)
class CountrySwitchRewiresApiTest {

    // Start on an EMPTY prefs store and leave it empty: every instrumented test
    // shares one app process and the store persists across runs, so a country
    // or city another test left behind would otherwise be this test's start.
    @get:Rule(order = 0)
    val fresh = FreshUserPreferences()

    @Before
    fun grantLocation() = grantCoarseLocation()

    @Test
    fun switchingCountryDropsTheRetainedViewModel() {
        val context = ApplicationProvider.getApplicationContext<Context>()
        runBlocking { UserPreferences(context).setCountryCode("pl") }

        ActivityScenario.launch(MainActivity::class.java).use { scenario ->
            val before = currentViewModel(scenario)

            // Switch to the UK deployment. MainActivity observes the persisted code
            // and, on a real change, clears the store + recreate()s.
            runBlocking { UserPreferences(context).setCountryCode("uk") }

            // Wait for the self-triggered recreate to settle, then read the current
            // activity's VM. Poll rather than fixed-sleep so the test isn't racy.
            val after = pollUntil({ currentViewModel(scenario) }) { it !== before }

            assertNotSame(
                "Switching country must rebuild the ViewModel so KinowoApi re-points " +
                    "to the new country's baseUrl (retaining it leaves UK requests hitting " +
                    "the PL backend, which returns empty).",
                before,
                after,
            )
        }
    }
}
