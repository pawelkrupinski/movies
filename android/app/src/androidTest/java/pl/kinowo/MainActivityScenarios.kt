package pl.kinowo

import android.Manifest
import android.content.Context
import androidx.lifecycle.ViewModelProvider
import androidx.test.core.app.ActivityScenario
import androidx.test.core.app.ApplicationProvider
import androidx.test.platform.app.InstrumentationRegistry
import pl.kinowo.ui.KinowoViewModel

/**
 * MainActivity requests approximate location on launch; pre-grant it so the
 * system dialog never steals focus (which would leave the activity paused and
 * ActivityScenario waiting for RESUMED).
 */
fun grantCoarseLocation() {
    val pkg = ApplicationProvider.getApplicationContext<Context>().packageName
    InstrumentationRegistry.getInstrumentation().uiAutomation
        .grantRuntimePermission(pkg, Manifest.permission.ACCESS_COARSE_LOCATION)
}

/**
 * The [KinowoViewModel] the CURRENT activity holds. The activity already created it in its
 * own store (via `by viewModels`), so ViewModelProvider returns that existing instance
 * without invoking a factory.
 */
fun currentViewModel(scenario: ActivityScenario<MainActivity>): KinowoViewModel {
    lateinit var vm: KinowoViewModel
    scenario.onActivity { vm = ViewModelProvider(it)[KinowoViewModel::class.java] }
    return vm
}
