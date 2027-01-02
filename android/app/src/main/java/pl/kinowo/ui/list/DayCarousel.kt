package pl.kinowo.ui.list

import androidx.compose.animation.core.Animatable
import androidx.compose.animation.core.tween
import androidx.compose.foundation.gestures.awaitEachGesture
import androidx.compose.foundation.gestures.awaitFirstDown
import androidx.compose.foundation.layout.Box
import androidx.compose.foundation.layout.Row
import androidx.compose.foundation.layout.fillMaxHeight
import androidx.compose.foundation.layout.fillMaxSize
import androidx.compose.foundation.layout.offset
import androidx.compose.foundation.layout.requiredWidth
import androidx.compose.foundation.layout.width
import androidx.compose.foundation.layout.wrapContentWidth
import androidx.compose.foundation.lazy.grid.LazyGridState
import androidx.compose.foundation.lazy.grid.rememberLazyGridState
import androidx.compose.runtime.Composable
import androidx.compose.runtime.LaunchedEffect
import androidx.compose.runtime.getValue
import androidx.compose.runtime.mutableStateOf
import androidx.compose.runtime.remember
import androidx.compose.runtime.rememberCoroutineScope
import androidx.compose.runtime.setValue
import androidx.compose.runtime.snapshotFlow
import androidx.compose.ui.Alignment
import androidx.compose.ui.Modifier
import androidx.compose.ui.draw.clipToBounds
import androidx.compose.ui.input.pointer.PointerEventPass
import androidx.compose.ui.input.pointer.pointerInput
import androidx.compose.ui.input.pointer.positionChange
import androidx.compose.ui.layout.onSizeChanged
import androidx.compose.ui.platform.LocalDensity
import androidx.compose.ui.unit.Dp
import androidx.compose.ui.unit.IntOffset
import androidx.compose.ui.input.pointer.AwaitPointerEventScope
import androidx.compose.ui.input.pointer.PointerId
import androidx.compose.ui.input.pointer.PointerInputChange
import androidx.compose.ui.input.pointer.PointerInputScope
import kotlinx.coroutines.CoroutineScope
import pl.kinowo.filter.releasedDayStep
import kotlin.math.abs
import kotlinx.coroutines.launch
import pl.kinowo.filter.DateFilter
import pl.kinowo.filter.previewDayIndex
import pl.kinowo.filter.wrappedDayIndex

// Fraction of the container width a drag must cross to commit a day change.
// Below it the gesture snaps back to the current day. Hand-tunable later.
private const val CommitFraction = 0.25f

// How quickly a committed swipe finishes sliding to the neighbour, and an
// aborted drag eases back to centre. Short so the day flips snappily.
private const val SettleDurationMs = 220

/**
 * A finger-following horizontal carousel over the four [DateFilter.presets]:
 * the centre column shows the selected day, the columns on either side reveal
 * the wrap-around previous / next day as the strip is dragged. Releasing past
 * [CommitFraction] of the width commits that neighbour as the new selected day
 * (via [onCommitDay]); a shorter drag eases back to the current day.
 *
 * Why hand-rolled and not a `HorizontalPager`: the revealed neighbour mirrors
 * the centre's VERTICAL scroll position during the drag, so the user lands on
 * the same place in the new day. A pager gives each page an independent
 * `LazyGridState` with no way to keep them in lock-step; here the centre owns
 * [sharedScroll] and the neighbours are slaved to it through a `snapshotFlow`.
 *
 * @param current the selected day; the strip is centred on it at rest.
 * @param sharedScroll the centre column's grid state — hoisted by the caller so
 *   [ScrollToTopOnChange] can animate it to the top after a committed day flip.
 * @param onCommitDay called once, with the newly-selected preset, the instant a
 *   swipe commits (after the slide animation, before the strip recentres).
 * @param onPreviewDay called continuously during a drag with the day a release
 *   would commit to RIGHT NOW — the current day until the drag crosses
 *   [CommitFraction], the neighbour past it, flipping back if the drag retreats.
 *   Lets the caller live-highlight the day pill without touching the selection,
 *   grid, or scroll. Also fired on drag end/abort with the resolved day so the
 *   highlight never stays stale. Defaults to a no-op for callers that don't
 *   surface a preview.
 * @param dayColumn renders one day's grid: given its preset, the [LazyGridState]
 *   to drive it, and a [Modifier] to apply, it lays out a full-width column.
 */
@Composable
fun DayCarousel(
    current: DateFilter,
    sharedScroll: LazyGridState,
    onCommitDay: (DateFilter) -> Unit,
    modifier: Modifier = Modifier,
    onPreviewDay: (DateFilter) -> Unit = {},
    dayColumn: @Composable (day: DateFilter, state: LazyGridState, modifier: Modifier) -> Unit,
) {
    val days = StripDays.around(current)

    // Independent scroll states for the revealed neighbours; mirrored off the
    // centre's [sharedScroll] during a drag so all three sit at the same offset.
    val previousScroll = rememberLazyGridState()
    val nextScroll = rememberLazyGridState()

    var containerWidthPx by remember { mutableStateOf(0) }
    val scope = rememberCoroutineScope()
    val strip = remember { StripDrag(scope) }

    MirrorScrollWhileDragged(strip, sharedScroll, previousScroll, nextScroll)

    Box(
        modifier
            .fillMaxSize()
            .clipToBounds()
            .onSizeChanged { containerWidthPx = it.width }
            .pointerInput(days.currentIndex, containerWidthPx) {
                if (containerWidthPx == 0) return@pointerInput
                swipeDays(strip, days, containerWidthPx.toFloat(), SwipeReport(onPreviewDay, onCommitDay))
            },
    ) {
        // Render the three-column strip (current centred at rest) only once the
        // width is known, so each column can be pinned to the container width.
        if (containerWidthPx > 0) {
            DayStrip(containerWidthPx, offsetPx = { strip.offset.value }) { columnModifier ->
                dayColumn(days.previous, previousScroll, columnModifier)
                dayColumn(days.current, sharedScroll, columnModifier)
                dayColumn(days.next, nextScroll, columnModifier)
            }
        }
    }
}

/** The three days on the strip: the selected one and its wrap-around neighbours. */
private class StripDays(val currentIndex: Int) {
    private val presets = DateFilter.presets
    val previous = at(wrappedDayIndex(currentIndex, -1, presets.size))
    val current = at(currentIndex)
    val next = at(wrappedDayIndex(currentIndex, +1, presets.size))

    fun at(index: Int): DateFilter = presets[index]

    companion object {
        fun around(selected: DateFilter) = StripDays(DateFilter.presets.indexOf(selected).coerceAtLeast(0))
    }
}

/** What a swipe tells the caller: the day a release would commit to, and the day it committed. */
private class SwipeReport(val onPreviewDay: (DateFilter) -> Unit, val onCommitDay: (DateFilter) -> Unit)

/** Drive [strip] from a finger on a container [width] px wide. */
private suspend fun PointerInputScope.swipeDays(strip: StripDrag, days: StripDays, width: Float, report: SwipeReport) {
    // Slide the strip to reveal [day] fully ([target] = ∓width), flip the
    // selected day, then recentre WITHOUT animating (the new current is now the
    // centre column).
    fun commit(day: DateFilter, target: Float) {
        // Land the pill highlight on the committed day immediately, so it never
        // lingers on a stale value while the slide animation plays out and so it
        // matches the selection the upstream onCommitDay sets (no flicker).
        report.onPreviewDay(day)
        strip.settleOnto(target) { report.onCommitDay(day) }
    }
    detectDaySwipe(
        isBlocked = { strip.isSettling },
        onStart = { strip.grab() },
        // Slide the strip and live-preview the day a release would land on
        // (current until the drag crosses CommitFraction, the neighbour past it).
        onDrag = { amount ->
            val offset = strip.slideBy(amount)
            val preview = previewDayIndex(offset, width, days.currentIndex, DateFilter.presets.size, CommitFraction)
            report.onPreviewDay(days.at(preview))
        },
        onEnd = {
            strip.release()
            when (releasedDayStep(strip.offset.value, width, CommitFraction)) {
                1 -> commit(days.next, -width)
                -1 -> commit(days.previous, width)
                // Abort: ease back to the current day, scroll untouched,
                // and snap the pill highlight back to the current day.
                else -> {
                    report.onPreviewDay(days.current)
                    strip.recentre()
                }
            }
        },
    )
}

/** The strip's drag: how far it is slid, whether a finger holds it, and whether a committed swipe is still landing. */
private class StripDrag(private val scope: CoroutineScope) {
    /** Drag offset in px: 0 = centred, negative = dragging left (next revealed from the right edge), positive =
     *  dragging right (previous revealed). */
    val offset = Animatable(0f)

    /** True only while a finger drag is in progress; gates the scroll mirror so it does NOT chase the post-commit
     *  scroll-to-top animation (which would fire a forceRemeasure from inside that animation's layout pass and
     *  crash). */
    var isDragging by mutableStateOf(false)
        private set

    /** Guards against starting a fresh drag while a commit/recentre is mid-flight — interrupting a swap leaves the
     *  strip and the selected day out of sync. */
    var isSettling by mutableStateOf(false)
        private set

    fun grab() {
        isDragging = true
        scope.launch { offset.stop() }
    }

    /** Slide by [amount] px, returning the offset slid to. */
    fun slideBy(amount: Float): Float {
        val target = offset.value + amount
        scope.launch { offset.snapTo(target) }
        return target
    }

    fun release() {
        isDragging = false
    }

    /** Animate to [target], report the arrival, then recentre without animating. */
    fun settleOnto(target: Float, onArrived: () -> Unit) {
        isSettling = true
        scope.launch {
            offset.animateTo(target, tween(SettleDurationMs))
            onArrived()
            offset.snapTo(0f)
            isSettling = false
        }
    }

    fun recentre() {
        scope.launch { offset.animateTo(0f, tween(SettleDurationMs)) }
    }
}

/**
 * Slave each neighbour to the centre's vertical scroll while the finger is
 * down, so the revealed day shows the same rows the user was looking at.
 * INSTANT (scrollToItem, not animate) to track the finger frame-for-frame;
 * differing column heights are clamped silently by scrollToItem. Restricting
 * to an active drag keeps it off the centre's own programmatic scrolls.
 */
@Composable
private fun MirrorScrollWhileDragged(strip: StripDrag, centre: LazyGridState, previous: LazyGridState, next: LazyGridState) {
    LaunchedEffect(centre, previous, next) {
        snapshotFlow {
            Triple(strip.isDragging, centre.firstVisibleItemIndex, centre.firstVisibleItemScrollOffset)
        }.collect { (active, index, offset) ->
            if (!active) return@collect
            previous.scrollToItem(index, offset)
            next.scrollToItem(index, offset)
        }
    }
}

/**
 * Axis-locks a day swipe. The day grid is an inner vertical scroller; by default
 * it wins the gesture in the main pass, so a horizontal day-swipe with any
 * vertical drift scrolled the list instead of changing the day (worst at the top,
 * where an up-drift reveals rows). We arbitrate in the INITIAL pass, which the
 * parent sees before the grid: once the drag crosses the touch slop, a
 * horizontal-dominant gesture is CLAIMED for the day-swipe (consumed, so the grid
 * never scrolls) and a vertical-dominant one is left untouched for the grid to
 * scroll.
 */
private suspend fun PointerInputScope.detectDaySwipe(
    isBlocked: () -> Boolean,
    onStart: () -> Unit,
    onDrag: (Float) -> Unit,
    onEnd: () -> Unit,
) {
    awaitEachGesture {
        val down = awaitFirstDown(requireUnconsumed = false)
        if (isBlocked()) return@awaitEachGesture
        val claimed = awaitHorizontalClaim(down.id) ?: return@awaitEachGesture
        onStart()
        onDrag(claimed)
        followHorizontally(down.id, onDrag)
        onEnd()
    }
}

/** [pointer]'s next move, or null once it lifts. */
private suspend fun AwaitPointerEventScope.awaitHeld(pointer: PointerId): PointerInputChange? =
    awaitPointerEvent(PointerEventPass.Initial).changes.firstOrNull { it.id == pointer }?.takeIf { it.pressed }

/** The horizontal distance dragged when the slop is crossed, claiming the gesture; null when it lifts first or
 *  turns out vertical. */
private suspend fun AwaitPointerEventScope.awaitHorizontalClaim(pointer: PointerId): Float? {
    var dx = 0f
    var dy = 0f
    while (true) {
        val change = awaitHeld(pointer) ?: return null
        dx += change.positionChange().x
        dy += change.positionChange().y
        if (abs(dx) < viewConfiguration.touchSlop && abs(dy) < viewConfiguration.touchSlop) continue
        if (abs(dx) <= abs(dy)) return null
        change.consume()
        return dx
    }
}

private suspend fun AwaitPointerEventScope.followHorizontally(pointer: PointerId, onDrag: (Float) -> Unit) {
    while (true) {
        val change = awaitHeld(pointer) ?: return
        val amount = change.positionChange().x
        change.consume()
        if (amount != 0f) onDrag(amount)
    }
}

/**
 * The strip of three container-wide columns, slid one width left so the centre
 * column sits in view, then by [offsetPx].
 */
@Composable
private fun DayStrip(containerWidthPx: Int, offsetPx: () -> Float, columns: @Composable (Modifier) -> Unit) {
    val widthDp: Dp = with(LocalDensity.current) { containerWidthPx.toDp() }
    Row(
        Modifier
            // Let the strip grow to three container-widths even though the
            // parent Box is only one wide, and ANCHOR the overflow at the
            // start edge (the default would CENTRE the overflow, shifting the
            // whole strip left by one width). Without unbounded width the Row
            // inherits a single-width max and the first column eats the whole
            // budget, leaving the centre + next columns measured at WIDTH 0 —
            // the centre grid then composes nothing at rest and cards only
            // appear mid-drag as a neighbour slides in. The Box's clipToBounds
            // hides the overflow; the offset places the centre at [0, width].
            .wrapContentWidth(align = Alignment.Start, unbounded = true)
            .requiredWidth(widthDp * 3)
            .fillMaxHeight()
            .offset { IntOffset(x = (-containerWidthPx + offsetPx()).toInt(), y = 0) },
    ) {
        columns(Modifier.width(widthDp).fillMaxHeight())
    }
}
