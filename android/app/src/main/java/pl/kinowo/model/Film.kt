package pl.kinowo.model

import kotlinx.serialization.Serializable

/**
 * Listing model — decoded straight off `GET /api/repertoire`, whose JSON
 * is emitted by the server's `MovieApiController.apiRepertoire`. Field names
 * match the wire shape 1:1 (the iOS `Film` Codable decodes the same bytes),
 * so no `@SerialName` remaps are needed.
 *
 * URL-bearing fields are kept as `String?` rather than a parsed URI type:
 * the server occasionally ships poster links to images that 404, and we'd
 * rather pass the raw string to Coil / an Intent and let it fail at fetch
 * time than drop the field at decode time.
 */
@Serializable
data class Film(
    val title: String,
    /** The film's canonical path segment on the web (`/{city}/movie/{slug}`),
     *  served by `/api/repertoire`. Null when talking to a server that predates
     *  the field — `filmShareUrl` then falls back to the legacy `?title=` form,
     *  which the server still answers (with a 301). */
    val slug: String? = null,
    /** What the search matches besides the title: the original title and, for one in another
     *  script, its romanisation ("大红灯笼高高挂", "da hong deng long gao gao gua"), computed by the
     *  server (`SearchTitles`) so the app needs no transliterator. Empty from an older server. */
    val searchTitles: List<String> = emptyList(),
    val posterURL: String? = null,
    /** Alternative poster URLs in source-priority order, tried in turn when
     *  `posterURL` fails to load (cinema CDNs intermittently 403/404). */
    val fallbackPosterURLs: List<String> = emptyList(),
    val runtimeMinutes: Int? = null,
    /** Release year — shown as a pill next to runtime (web `.pill.year`). */
    val releaseYear: Int? = null,
    /** Genre labels in source-priority order. The card shows the first
     *  three; the detail screen shows them all (web `.pill.genre`). */
    val genres: List<String> = emptyList(),
    /** Age-rating certificate (e.g. BBFC "15", "PG", "12A", "U", "18"),
     *  shown as a meta pill. Null for films the source gives no rating —
     *  most non-UK titles today — and defaulted null so payloads that
     *  predate the field still decode. */
    val ageRating: String? = null,
    val ratings: Ratings = Ratings.EMPTY,
    val countries: List<String> = emptyList(),
    val directors: List<String> = emptyList(),
    val cast: List<String> = emptyList(),
    val showings: List<DayShowings> = emptyList(),
) {
    /** Title is the stable identity (matches iOS `Film.id`). */
    val id: String get() = title

    /** Whether the search [query] (any case) is in the title or one of [searchTitles]. */
    fun matchesSearch(query: String): Boolean {
        val needle = query.lowercase()
        return title.lowercase().contains(needle) || searchTitles.any { it.lowercase().contains(needle) }
    }

    /** Full poster chain: primary first, then declared fallbacks. */
    val posterChain: List<String>
        get() = (listOfNotNull(posterURL) + fallbackPosterURLs)

    /** Per-cinema external film-page links for the detail screen, derived
     *  from the showings tree (each cinema-group already carries its
     *  `cinemaURL`). Deduped by cinema, ordered alphabetically by display
     *  name — matches what the web `/movie` page emitted as `cinema-link`
     *  buttons, so no scraping is needed. */
    val cinemaLinks: List<CinemaLink>
        get() = showings
            .asSequence()
            .flatMap { it.cinemas.asSequence() }
            .mapNotNull { cg -> cg.cinemaURL?.let { CinemaLink(cg.cinema, it) } }
            .distinctBy { it.cinema }
            .sortedBy { it.cinema }
            .toList()

    /** Earliest screening as a sortable `YYYY-MM-DDTHH:MM` string across every
     *  cinema and day this film carries — the Android twin of the web's
     *  `group.date + 'T' + badge.time` earliest. Lexicographic order matches
     *  chronological order thanks to the fixed-width ISO layout. Films with no
     *  showings (never reached after filtering) sort last. */
    val earliestShowing: String
        get() = showings.asSequence()
            .flatMap { day -> day.cinemas.asSequence().flatMap { it.showtimes.asSequence() }.map { "${day.date}T${it.time}" } }
            .minOrNull() ?: "￿"
}

/** A cinema's external film-page link, shown as a pill on the detail screen. */
data class CinemaLink(val cinema: String, val url: String)

@Serializable
data class Ratings(
    val imdb: Double? = null,
    val imdbURL: String? = null,
    val metascore: Int? = null,
    val metacriticURL: String? = null,
    val rottenTomatoes: Int? = null,
    val rottenTomatoesURL: String? = null,
    val filmweb: Double? = null,
    val filmwebURL: String? = null,
    /** `true` when [filmwebURL] is the film's own Filmweb page but Filmweb has no rating yet
     *  (a new release). `false` when the key is absent (the server omits it otherwise, and builds that predate it);
     *  without it [filmwebURL] can be a search page, which is not worth a pill. */
    val filmwebRatingPending: Boolean = false,
) {
    /** An IMDb id is known (`imdbURL` exists only for one) but there is no score yet. */
    val imdbPending: Boolean
        get() = imdb == null && !imdbURL.isNullOrEmpty()

    /** A Filmweb page is known but Filmweb has no score yet. */
    val filmwebPending: Boolean
        get() = filmweb == null && filmwebRatingPending && !filmwebURL.isNullOrEmpty()

    /** No pill to draw: no score and no rating-less IMDb / Filmweb link. */
    val isEmpty: Boolean
        get() = imdb == null && metascore == null && rottenTomatoes == null && filmweb == null &&
            !imdbPending && !filmwebPending

    /** Weighted average used by the "Ocena" sort, mirroring the server's
     *  `MovieRecord.weightedRating`: each present score normalised to a 0–10
     *  scale, averaged; 0.0 when no scores exist (so unrated films sink). */
    val weighted: Double
        get() {
            val parts = listOfNotNull(imdb, filmweb, metascore?.let { it / 10.0 }, rottenTomatoes?.let { it / 10.0 })
            return if (parts.isEmpty()) 0.0 else parts.sum() / parts.size
        }

    companion object {
        val EMPTY = Ratings()
    }
}

@Serializable
data class DayShowings(
    /** `YYYY-MM-DD`, comparable as a string thanks to ISO layout. */
    val date: String,
    /** Day-and-date label exactly as the web app renders it in the
     *  DEPLOYMENT's own default language (e.g. "Czwartek 21 maja" on the
     *  Polish deployment) — decoded for wire compatibility, but NOT shown:
     *  it stays wrong once the visitor picks an in-app language other than
     *  the deployment default (`UserPreferences.selectedLanguageTag`).
     *  `Showings.kt` derives the displayed label from [date] instead, via
     *  [DateLabel.format], which follows the current locale. */
    val label: String,
    val cinemas: List<CinemaShowings>,
)

@Serializable
data class CinemaShowings(
    val cinema: String,
    val cinemaURL: String? = null,
    val showtimes: List<Showtime>,
)

@Serializable
data class Showtime(
    /** `HH:MM`. */
    val time: String,
    /** Space-separated format tokens ("2D NAP", "IMAX 3D", …). */
    val format: String = "",
    val room: String? = null,
    val bookingURL: String? = null,
) {
    val id: String get() = "$time|$format|${bookingURL ?: ""}"

    /**
     * Room/hall name to surface on a long-press, or `null` when the scraper
     * left it blank (e.g. Apollo, Rialto) or it's only whitespace — so a
     * blank value never pops an empty tooltip. Mirrors iOS `displayRoom`.
     */
    val displayRoom: String? get() = room?.trim()?.ifEmpty { null }
}
