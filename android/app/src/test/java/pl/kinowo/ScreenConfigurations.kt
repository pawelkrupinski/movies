package pl.kinowo

import android.content.res.Configuration
import androidx.compose.runtime.Composable
import androidx.compose.runtime.CompositionLocalProvider
import androidx.compose.ui.platform.LocalConfiguration

/** A phone whose portrait width is 360 dp, rendered in the given orientation.
 *  Landscape widens the live `screenWidthDp` to 800 (the long edge) but keeps
 *  `smallestScreenWidthDp` at 360 — exactly what a real device reports. */
@Composable
fun AsPhone(landscape: Boolean, content: @Composable () -> Unit) {
    val config = Configuration(LocalConfiguration.current).apply {
        smallestScreenWidthDp = 360
        if (landscape) {
            orientation = Configuration.ORIENTATION_LANDSCAPE
            screenWidthDp = 800
            screenHeightDp = 360
        } else {
            orientation = Configuration.ORIENTATION_PORTRAIT
            screenWidthDp = 360
            screenHeightDp = 800
        }
    }
    CompositionLocalProvider(LocalConfiguration provides config, content = content)
}

/** Render [content] as if the device's portrait width were [screen] dp, so
 *  width-keyed sizing (`smallestScreenWidthDp`, via `layoutWidthDp`) picks up
 *  that width. In portrait `screenWidthDp == smallestScreenWidthDp`, so both
 *  are pinned to [screen]. */
@Composable
fun AtWidth(screen: Int, content: @Composable () -> Unit) {
    val config = Configuration(LocalConfiguration.current).apply {
        screenWidthDp = screen
        smallestScreenWidthDp = screen
    }
    CompositionLocalProvider(LocalConfiguration provides config, content = content)
}
