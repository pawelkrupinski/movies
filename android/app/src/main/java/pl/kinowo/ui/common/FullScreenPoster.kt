package pl.kinowo.ui.common

import androidx.compose.animation.core.animate
import androidx.compose.animation.core.spring
import androidx.compose.animation.core.tween
import androidx.compose.foundation.gestures.detectTapGestures
import androidx.compose.foundation.gestures.detectVerticalDragGestures
import androidx.compose.foundation.gestures.rememberTransformableState
import androidx.compose.foundation.gestures.transformable
import androidx.compose.foundation.layout.Box
import androidx.compose.foundation.layout.fillMaxSize
import androidx.compose.foundation.layout.padding
import androidx.compose.ui.res.painterResource
import androidx.compose.material3.Icon
import androidx.compose.material3.IconButton
import androidx.compose.runtime.Composable
import androidx.compose.runtime.getValue
import androidx.compose.runtime.mutableFloatStateOf
import androidx.compose.runtime.mutableStateOf
import androidx.compose.runtime.remember
import androidx.compose.runtime.rememberCoroutineScope
import androidx.compose.runtime.setValue
import androidx.compose.ui.Alignment
import androidx.compose.ui.Modifier
import androidx.compose.ui.draw.drawBehind
import androidx.compose.ui.geometry.Offset
import androidx.compose.ui.graphics.Color
import androidx.compose.ui.graphics.graphicsLayer
import androidx.compose.ui.input.pointer.pointerInput
import androidx.compose.ui.layout.ContentScale
import androidx.compose.ui.platform.LocalConfiguration
import androidx.compose.ui.platform.LocalDensity
import androidx.compose.ui.platform.testTag
import androidx.compose.ui.res.stringResource
import androidx.compose.ui.unit.dp
import androidx.compose.ui.window.Dialog
import androidx.compose.ui.window.DialogProperties
import androidx.compose.runtime.MutableFloatState
import kotlinx.coroutines.CoroutineScope
import kotlinx.coroutines.launch
import kotlin.math.abs
import pl.kinowo.R

/** How long a thrown poster takes to leave the screen. */
private const val FLY_OFF_MS = 220

/** testTag the UI/unit tests use to find the open viewer. */
const val FullScreenPosterTag = "fullScreenPoster"

/**
 * Full-screen poster viewer: a black-backdrop dialog showing the whole poster
 * (Fit, letterboxed), pinch-to-zoom and pan up to 5×, dismissed by a tap on the
 * backdrop, the close button, a swipe up or down (while not zoomed in), or the
 * system back gesture. Opened from the detail screen by tapping or long-pressing
 * the header poster. Reuses [PosterImage] so the fallback-chain logic stays in
 * one place. Mirrors the iOS full-screen cover.
 */
@Composable
fun FullScreenPoster(
    chain: List<String>,
    contentDescription: String?,
    onDismiss: () -> Unit,
) {
    Dialog(
        onDismissRequest = onDismiss,
        // The poster fills the whole screen, not the centred platform dialog box.
        properties = DialogProperties(usePlatformDefaultWidth = false),
    ) {
        PosterViewer(chain, contentDescription, onDismiss)
    }
}

/** The dialog's content: the backdrop with its gestures, the zoomed poster on it and the close button. */
@Composable
private fun PosterViewer(chain: List<String>, contentDescription: String?, onDismiss: () -> Unit) {
    val scope = rememberCoroutineScope()
    val density = LocalDensity.current
    val screenHeightPx = with(density) { LocalConfiguration.current.screenHeightDp.dp.toPx() }
    val dismissPx = with(density) { 80.dp.toPx() }

    val zoom = remember { PosterZoom() }
    // Vertical translation of an in-progress swipe-to-dismiss (only while not
    // zoomed). The poster follows the finger; on release it either flies the
    // rest of the way off-screen (dismiss) or springs back to centre.
    val dismissY = remember { mutableFloatStateOf(0f) }
    val transform = rememberTransformableState { zoomChange, panChange, _ -> zoom.apply(zoomChange, panChange) }
    Box(
        modifier = Modifier
            .fillMaxSize()
            .dimmedBy(dismissY, screenHeightPx)
            .testTag(FullScreenPosterTag)
            // Tap anywhere on the backdrop to dismiss.
            .pointerInput(Unit) { detectTapGestures(onTap = { onDismiss() }) }
            .transformable(transform)
            // Swipe up or down to flick the poster away — but only at rest
            // (scale == 1×). While zoomed in, a vertical drag pans instead, so
            // the detector steps aside above 1×. Placed AFTER transformable so it
            // wins the single-finger vertical drag in the main pass (transformable
            // would otherwise consume it as a pan before this detector could claim
            // it for dismissal).
            .then(
                if (zoom.scale > 1f) Modifier
                else Modifier.flickToDismiss(dismissY, Flick(dismissPx, screenHeightPx), scope, onDismiss),
            ),
        contentAlignment = Alignment.Center,
    ) {
        PosterImage(
            chain = chain,
            contentDescription = contentDescription,
            contentScale = ContentScale.Fit,
            background = Color.Transparent,
            modifier = Modifier
                .fillMaxSize()
                .graphicsLayer {
                    scaleX = zoom.scale
                    scaleY = zoom.scale
                    translationX = zoom.offset.x
                    translationY = zoom.offset.y + dismissY.floatValue
                },
        )
        CloseButton(onDismiss, Modifier.align(Alignment.TopEnd).padding(8.dp))
    }
}

/** How far the poster is pinched in (1× to 5×) and panned. */
private class PosterZoom {
    var scale by mutableFloatStateOf(1f)
        private set
    var offset by mutableStateOf(Offset.Zero)
        private set

    fun apply(zoomChange: Float, panChange: Offset) {
        scale = (scale * zoomChange).coerceIn(1f, 5f)
        // Only pan while zoomed in; snap back to centre at 1×.
        offset = if (scale > 1f) offset + panChange else Offset.Zero
    }
}

@Composable
private fun CloseButton(onClick: () -> Unit, modifier: Modifier) {
    IconButton(onClick = onClick, modifier = modifier) {
        Icon(painterResource(R.drawable.ic_close), contentDescription = stringResource(R.string.close), tint = Color.White)
    }
}

/** The black backdrop, dimming toward transparent in step with the swipe — fully clear by the time the poster has
 *  travelled a screen-height off, so the fly-off reads as a dismissal and the screen behind shows through.
 *  drawBehind reads [dismissY] at draw time, so the drag repaints without recomposing. */
private fun Modifier.dimmedBy(dismissY: MutableFloatState, screenHeightPx: Float): Modifier = drawBehind {
    val progress = (abs(dismissY.floatValue) / screenHeightPx).coerceIn(0f, 1f)
    drawRect(Color.Black, alpha = 1f - progress)
}

/** How far a swipe must travel to dismiss, and how far the poster then flies. */
internal class Flick(val thresholdPx: Float, val screenHeightPx: Float) {
    /** Where a poster released at [dismissY] flies off to, in the thrown direction — so an up-swipe exits up and a
     *  down-swipe exits down (mirrors the iOS fly-off) — or null when it was not thrown far enough. */
    fun targetFor(dismissY: Float): Float? = when {
        abs(dismissY) <= thresholdPx -> null
        dismissY < 0f -> -screenHeightPx
        else -> screenHeightPx
    }
}

private fun Modifier.flickToDismiss(
    dismissY: MutableFloatState,
    flick: Flick,
    scope: CoroutineScope,
    onDismiss: () -> Unit,
): Modifier = pointerInput(Unit) {
    detectVerticalDragGestures(
        onDragEnd = {
            val target = flick.targetFor(dismissY.floatValue)
            scope.launch {
                if (target == null) {
                    // Not far enough: settle back to centre.
                    animate(dismissY.floatValue, 0f, animationSpec = spring()) { v, _ -> dismissY.floatValue = v }
                } else {
                    animate(dismissY.floatValue, target, animationSpec = tween(FLY_OFF_MS)) { v, _ -> dismissY.floatValue = v }
                    onDismiss()
                }
            }
        },
        onVerticalDrag = { change, amount ->
            dismissY.floatValue += amount
            change.consume()
        },
    )
}
