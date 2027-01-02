package pl.kinowo.filter

import java.time.Instant
import java.time.ZoneId
import pl.kinowo.model.CinemaCatalog
import pl.kinowo.model.Film

/** What the person has put away: the films hidden and the cinemas unticked. */
data class Suppressions(val hiddenFilms: Set<String> = emptySet(), val disabledCinemas: Set<String> = emptySet())

/** When and where a listing is read: the instant, the city's zone, and the country whose version a slot naming none is
 *  taken to be ([FilmTagPills.IMPLIED_VERSIONS]: Poland's NAP). */
data class ListingMoment(val now: Instant, val zone: ZoneId = WARSAW, val countryCode: String? = null)

/** A name with how many films carry it — drives the country/director/cast lists. */
data class NameCount(val name: String, val count: Int)

/**
 * What the loaded repertoire offers the Filtry sheet — its cinemas and the four
 * name universes — and the listing it leaves for a set of filter axes. Pure:
 * every input is a parameter, so the screens and the deep-link router share one
 * rule and a test needs no ViewModel. iOS's `FilterFacets` / `ListingFilters`.
 */
object FilterFacets {
    /** Distinct cinema names anywhere in the payload, sorted by pill name. */
    fun allCinemas(all: List<Film>): List<String> {
        val seen = LinkedHashSet<String>()
        for (film in all) for (day in film.showings) for (c in day.cinemas) seen.add(c.cinema)
        return seen.sortedBy { CinemaSection.pillName(it) }
    }

    /** What Wyczyść leaves of the global [disabled] set: every cinema of this city ticked again — the whole
     *  [catalog], venues with no showings today included (the owner, 2026-11-15: a reset that leaves a box in the
     *  Kina list unticked is no reset), plus any cinema [films] show that the catalog doesn't name yet. A cinema
     *  unticked in another city stays unticked: it narrows nothing here. iOS `ListingFilters.Cleared`; the web's
     *  `resetFormatFilter` re-ticks `ALL_CINEMAS`, the city's catalogue. */
    fun clearedDisabledCinemas(disabled: Set<String>, catalog: CinemaCatalog, films: List<Film>): Set<String> =
        disabled - catalog.cinemas.toSet() - allCinemas(films).toSet()

    fun allCountries(all: List<Film>): List<NameCount> = countBy(all) { it.countries }
    fun allGenres(all: List<Film>): List<NameCount> = countBy(all) { it.genres }
    fun allDirectors(all: List<Film>): List<NameCount> = countBy(all) { it.directors }
    fun allCast(all: List<Film>): List<NameCount> = countBy(all) { it.cast }

    /** How often each value appears across [all], most frequent first, ties in
     *  case-insensitive name order. */
    fun countBy(all: List<Film>, select: (Film) -> List<String>): List<NameCount> {
        val counts = HashMap<String, Int>()
        for (film in all) for (name in select(film)) counts[name] = (counts[name] ?: 0) + 1
        return counts.entries
            .map { NameCount(it.key, it.value) }
            .sortedWith(compareByDescending<NameCount> { it.count }.thenBy(String.CASE_INSENSITIVE_ORDER) { it.name })
    }

    /** The filtered, sorted listing of one [date] page, as read at [moment]. */
    fun filmsFor(
        all: List<Film>,
        date: DateFilter,
        axes: FilterAxes,
        suppressions: Suppressions,
        moment: ListingMoment,
    ): List<Film> =
        all.filteredFor(date, axes.copy(format = axes.format.applicable(all)), suppressions, moment).sortedFor(axes.sort)

    /**
     * Whether any filter narrows the listing — lights the Filtry icon.
     * [cityCinemas] scopes the cinema clause to the current city: the excluded
     * set is global, so a cinema unticked in another city lingers in it and must
     * not light the icon here (see [CinemaFilterSection.enabledCount]).
     */
    fun filtersActive(
        all: List<Film>,
        axes: FilterAxes,
        cityCinemas: List<String>,
        disabledCinemas: Set<String>,
        hidden: Set<String>,
    ): Boolean =
        !axes.format.applicable(all).isEmpty ||
            CinemaFilterSection(CinemaCatalog(cityCinemas, emptyList()), disabledCinemas)
                .let { it.enabledCount < it.cityCinemas.size } ||
            hidden.isNotEmpty() ||
            axes.excludedCountries.isNotEmpty() ||
            axes.excludedGenres.isNotEmpty() ||
            axes.excludedDirectors.isNotEmpty() ||
            axes.excludedCast.isNotEmpty()
}

/** One snapshot of the listing's per-screen filter axes, as [FilterFacets] reads them. */
data class FilterAxes(
    val format: FormatFilter = FormatFilter.EMPTY,
    val query: String = "",
    val sort: SortOption = SortOption.DEFAULT,
    val excludedCountries: Set<String> = emptySet(),
    val excludedGenres: Set<String> = emptySet(),
    val excludedDirectors: Set<String> = emptySet(),
    val excludedCast: Set<String> = emptySet(),
)
