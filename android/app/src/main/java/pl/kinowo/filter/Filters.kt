package pl.kinowo.filter

import java.time.format.DateTimeParseException
import pl.kinowo.model.CinemaShowings
import pl.kinowo.model.DayShowings
import pl.kinowo.model.Film
import pl.kinowo.model.Showtime
import java.time.Instant
import java.time.LocalDateTime
import java.time.ZoneId
import java.time.format.DateTimeFormatter

/** The app's historical default zone — the default for the pruning and day-bucket
 *  helpers, kept so every existing PL-only call site (and its tests) behaves
 *  exactly as before without passing a zone. UK/DE call sites thread the selected
 *  country's zone in explicitly. */
internal val WARSAW: ZoneId = ZoneId.of("Europe/Warsaw")

private val ISO_DATE: DateTimeFormatter = DateTimeFormatter.ofPattern("yyyy-MM-dd")
private val WALL_CLOCK_DATE_TIME: DateTimeFormatter = DateTimeFormatter.ofPattern("yyyy-MM-dd HH:mm")

/**
 * Date axis of the Filtry bar. Dated options first (Dziś / Jutro / 7 dni),
 * the catch-all `Wszystkie` pushed rightmost so the row reads narrow → broad.
 *
 * The fixed options are an [enum][Kind] rather than parameterless `object`
 * subclasses: a sealed class whose companion (and the ViewModel's default)
 * reference its own nested `object`s is a circular class-init hazard (outer ⇄
 * companion ⇄ objects). On the Android runtime that initialised the singletons
 * inconsistently — once as a `null` in `presets` (launch crash), and
 * intermittently leaving the default filter behaving as a different option than
 * `Today`. Enum constants initialise eagerly in one well-defined static block
 * with no cycle, so `Kind.TODAY` is always the same value. The public API
 * (`DateFilter.Today`, `.Anytime`, `.Specific(...)`, `.presets`, `.matches`)
 * is unchanged.
 *
 * The user-facing label is NOT a field here — the domain stays free of
 * Android string resources. It's resolved per-locale at the composable call
 * site by `DateFilter.labelText()` (see `ui/common/FilterLabels.kt`).
 */
sealed interface DateFilter {
    /** Whether `date` falls in this filter's window, judged in [zone] — the
     *  selected country's local zone, so near midnight a UK user sees the London
     *  day, not the Warsaw one. */
    fun matches(date: String, now: Instant, zone: ZoneId = WARSAW): Boolean

    enum class Kind : DateFilter {
        TODAY,
        TOMORROW,
        WEEK,
        ANYTIME;

        override fun matches(date: String, now: Instant, zone: ZoneId): Boolean {
            val todayDate = now.atZone(zone).toLocalDate()
            return when (this) {
                ANYTIME -> true
                TODAY -> date == todayDate.format(ISO_DATE)
                TOMORROW -> date == todayDate.plusDays(1).format(ISO_DATE)
                WEEK -> {
                    val today = todayDate.format(ISO_DATE)
                    val in6 = todayDate.plusDays(6).format(ISO_DATE)
                    date in today..in6
                }
            }
        }
    }

    data class Specific(val date: String) : DateFilter {
        override fun matches(date: String, now: Instant, zone: ZoneId): Boolean = date == this.date
    }

    companion object {
        val Anytime: DateFilter get() = Kind.ANYTIME
        val Today: DateFilter get() = Kind.TODAY
        val Tomorrow: DateFilter get() = Kind.TOMORROW
        val Week: DateFilter get() = Kind.WEEK

        // Dated options first, catch-all rightmost.
        val presets: List<DateFilter> get() = listOf(Kind.TODAY, Kind.TOMORROW, Kind.WEEK, Kind.ANYTIME)
        fun iso(now: Instant, zone: ZoneId = WARSAW): String = now.atZone(zone).toLocalDate().format(ISO_DATE)
    }
}

/**
 * Sort axis of the Filtry menu, mirroring the web's "Sortuj" dropdown
 * (`js/shared/filters.js` `compareCards`): nearest upcoming showing first
 * (default), or highest weighted rating first. Both tie-break to the earliest
 * showing and then to input order (the sort is stable), as on the web.
 *
 * The per-locale label is resolved at the composable call site by
 * `SortOption.labelText()` (see `ui/common/FilterLabels.kt`), so the domain
 * enum carries no Android string resources.
 */
enum class SortOption {
    EARLIEST,
    RATING;

    companion object {
        val DEFAULT = EARLIEST
    }
}

/** Does any showtime, on any loaded day, screen in IMAX? The Filtry sheet
 *  offers "IMAX only" just then — the web's `hasImaxShowtime` twin. */
fun List<Film>.hasImaxShowtime(): Boolean =
    any { film ->
        film.showings.any { day ->
            day.cinemas.any { cg -> cg.showtimes.any { "IMAX" in it.format.split(" ") } }
        }
    }

/** Whether only IMAX showtimes pass. */
enum class ImaxFilter { All, Only }

/**
 * Format axis of the Filtry dropdown: Wymiar / Wersja / IMAX format tokens
 * combined with a from-hour lower bound. Each axis independent — empty
 * radio strings mean "no constraint", `fromHour < 0` means "Dowolna". A
 * showtime passes when EVERY non-empty constraint matches.
 */
data class FormatFilter(
    val dimension: String = "",   // "" | "2D" | "3D"
    val language: String = "",    // "" | one of the country's `VersionTokens` ("NAP" | "DUB" in Poland)
    val imax: ImaxFilter = ImaxFilter.All,
    val fromHour: Int = -1,       // -1 = Dowolna
    val fromMinute: Int = 0,
) {
    val isEmpty: Boolean
        get() = dimension.isEmpty() && language.isEmpty() && imax == ImaxFilter.All && fromHour < 0

    private val requiredTokens: List<String>
        get() = buildList {
            if (dimension.isNotEmpty()) add(dimension)
            if (language.isNotEmpty()) add(language)
            if (imax == ImaxFilter.Only) add("IMAX")
        }

    /** `null` when the user picked "Dowolna" (any time). */
    val fromMinutes: Int?
        get() = if (fromHour >= 0) fromHour * 60 + fromMinute else null

    /** This filter minus any axis [films] can't satisfy: an IMAX pick carried
     *  into a city with no IMAX showtime (a city switch, a deep link) would
     *  blank the list while the sheet — which hides the toggle there — offers
     *  no way to undo it. Kept, not cleared, so it applies again back in an
     *  IMAX city. Mirrors the web, whose checkbox isn't rendered at all there. */
    fun applicable(films: List<Film>): FormatFilter =
        if (imax == ImaxFilter.Only && !films.hasImaxShowtime()) copy(imax = ImaxFilter.All) else this

    /** [impliedVersion] is the country's version of a slot naming none ([FilmTagPills.IMPLIED_VERSIONS]:
     *  Poland's NAP), and a slot naming no dimension is 2D — read as the detail screen's tag pills read it. */
    fun matches(showtime: Showtime, impliedVersion: String?): Boolean {
        val tokens = requiredTokens
        if (tokens.isNotEmpty()) {
            val badge = FilmTagPills.slotTokens(showtime.format, impliedVersion)
            for (t in tokens) if (t !in badge) return false
        }
        val from = fromMinutes
        if (from != null) {
            val parts = showtime.time.split(":").mapNotNull { it.toIntOrNull() }
            // Unparseable time → never filtered out (matches the web guard).
            if (parts.size == 2 && (parts[0] * 60 + parts[1]) < from) return false
        }
        return true
    }

    companion object {
        val EMPTY = FormatFilter()
    }
}

/**
 * Combines a screening's date + time into a wall-clock moment in the cinema's
 * local [zone][ZoneId] — Warsaw for a Polish city, Europe/London for a UK one,
 * matching the zone the server prunes against — so `prunedPastShowings` and any
 * future caller share one notion of "is this slot still future" and "what minute
 * does this cinema's earliest slot start".
 */
object ShowtimeClock {
    /** A slot is "future" if its wall-clock dateTime (read in [zone]) is strictly
     *  after `now - 30min` (a screening that started 25 min ago is still live).
     *  Unparseable times are kept — never silently drop a badge we can't
     *  reason about. */
    fun isFuture(slot: Showtime, date: String, now: Instant, zone: ZoneId = WARSAW): Boolean {
        val dt = wallClockInstant(date, slot.time, zone) ?: return true
        return dt.isAfter(now.minusSeconds(30 * 60))
    }

    /** Minute-of-day of the earliest slot in a cinema-group; sentinel
     *  `Int.MAX_VALUE` for an empty list to keep the comparator total. */
    fun earliestMinutes(cg: CinemaShowings): Int =
        cg.showtimes.mapNotNull(::minutesOfDay).minOrNull() ?: Int.MAX_VALUE

    private fun minutesOfDay(slot: Showtime): Int? {
        val parts = slot.time.split(":").mapNotNull { it.toIntOrNull() }
        return if (parts.size == 2) parts[0] * 60 + parts[1] else null
    }

    private fun wallClockInstant(date: String, time: String, zone: ZoneId): Instant? = try {
        LocalDateTime.parse("$date $time", WALL_CLOCK_DATE_TIME).atZone(zone).toInstant()
    } catch (_: DateTimeParseException) {
        null
    }
}
