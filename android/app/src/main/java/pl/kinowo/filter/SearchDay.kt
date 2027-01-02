package pl.kinowo.filter

import java.time.Instant
import java.time.ZoneId

/** Whether a day was picked while the search ran. */
enum class DayPick { None, Made }

/**
 * A search's day. A search looks through EVERY day: the first letter typed moves the listing to
 * "All" and remembers the day it was on; clearing the search goes back there -- unless a day was
 * picked while it ran (a tap, a swipe), which then stays. While the search shows every day, the
 * days it brought in are drawn lighter ([outsideDays]). The web's twin is `onSearchInput` in
 * `js/shared/search-day.js`, iOS's `SearchDay.swift`. Immutable, so a Compose state holding it recomposes.
 */
data class SearchDay(
    /** The day the listing was on when the search began; null while no search runs. */
    val origin: DateFilter? = null,
    val pick: DayPick = DayPick.None,
) {
    /** The next state, and the day to move the listing to (null: leave it where it is). */
    data class Change(val next: SearchDay, val moveTo: DateFilter?)

    /** The search box now reads [query] while the listing shows [showing]. */
    fun queryChanged(query: String, showing: DateFilter): Change {
        val searching = query.isNotBlank()
        return when {
            searching && origin == null -> Change(SearchDay(origin = showing), moveUnless(showing, DateFilter.Anytime))
            !searching && origin != null -> Change(SearchDay(), moveUnless(showing, if (pick == DayPick.Made) null else origin))
            else -> Change(this, null)
        }
    }

    /** [target], unless the listing is already showing it. */
    private fun moveUnless(showing: DateFilter, target: DateFilter?): DateFilter? = target?.takeIf { it != showing }

    /** The person moved the day (not [queryChanged]'s answer): mid-search, that day stays. */
    fun dayPicked(): SearchDay = if (origin != null) copy(pick = DayPick.Made) else this

    /** The day the search began from, while nothing has been picked since; else null. */
    val outsideOf: DateFilter? get() = if (pick == DayPick.Made) null else origin

    /** On the page for [page]: whether a day ("YYYY-MM-DD") is one the search brought in, to draw
     *  lighter -- only on the "All" page, measured on the city's clock. Null when none is. */
    fun outsideDays(page: DateFilter, now: Instant, zone: ZoneId = WARSAW): ((String) -> Boolean)? {
        val from = outsideOf ?: return null
        if (page != DateFilter.Anytime) return null
        return { date -> !from.matches(date, now, zone) }
    }
}
