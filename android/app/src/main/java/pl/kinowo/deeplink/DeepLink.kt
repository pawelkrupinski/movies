package pl.kinowo.deeplink

import java.net.URISyntaxException
import pl.kinowo.filter.DateFilter
import pl.kinowo.filter.FormatFilter
import pl.kinowo.filter.ImaxFilter
import pl.kinowo.filter.SortOption
import pl.kinowo.model.Cities
import pl.kinowo.model.City
import pl.kinowo.model.GenreSpellings
import pl.kinowo.model.VersionTokens
import pl.kinowo.model.slugsLeadingHere
import java.net.URI
import java.net.URLDecoder

/**
 * A parsed deep link into the app — the Android counterpart of iOS `DeepLink`.
 *
 * The grammar mirrors the web URLs one-for-one so the SAME links — on either
 * public host (`kinowo.net`, and `showtimes.cc` where the country is a leading
 * path segment) — open the app via App Links, including the
 * copy-to-clipboard filter links, whose query string decodes back into
 * [DeepLinkFilters]. The `kinowo://` custom scheme is accepted too (host = city
 * slug).
 *
 *   https://kinowo.net/poznan/                       → city
 *   https://kinowo.net/poznan/?dim=2D&genre=Komedia   → city + filters
 *   https://kinowo.net/poznan/movie?title=Oppenheimer  → city + film detail
 *   https://showtimes.cc/uk/london/                   → city (UK deployment)
 *   https://showtimes.cc/us/california/film/dune      → film (US deployment)
 *   kinowo://poznan/                                      → city (custom scheme)
 *   kinowo://poznan/movie?title=Oppenheimer                → film (custom scheme)
 *
 * Parsed with [java.net.URI] (not `android.net.Uri`) so it's a pure function,
 * unit-tested on the JVM in `testDebugUnitTest` without Robolectric.
 */
data class DeepLink(
    val citySlug: String,
    /** Set for the legacy `/:city/movie?title=…` form; the title is the film's
     *  identity, matched against the loaded repertoire once it arrives. Links
     *  minted before the slug switch — and by app builds still in the wild —
     *  carry this, so it stays supported. */
    val filmTitle: String?,
    /** Set for the canonical `/:city/movie/{slug}` form, matched against the
     *  `slug` each film carries from `/api/repertoire`. */
    val filmSlug: String? = null,
    val filters: DeepLinkFilters,
    /** The country the link's city belongs to: the one its URL names
     *  (`showtimes.cc/us/…`, `kinowo.net/…` → `pl`), else the one resolved for
     *  its slug. Every country owns its own slugs, so `/uk/york/` and
     *  `/us/york/` are two cities. */
    val countryCode: String,
) {
    companion object {
        // Every public HOST the site answers on — a link on any of them opens the
        // app. Two, not five: Poland owns kinowo.net, and the four Showtimes
        // countries share showtimes.cc, told apart by a leading path segment
        // rather than a subdomain. Mirrors the base-URL hosts of `Country.all`;
        // keep in sync when a country is added, alongside the AndroidManifest
        // App Link filter.
        private val WEB_HOSTS = setOf(
            "kinowo.net", "www.kinowo.net",
            "showtimes.cc", "www.showtimes.cc",
        )

        /** Leading path segments that name a COUNTRY rather than a city, on a
         *  host several countries share (`showtimes.cc/uk/kent/`). Dropped
         *  before the city is read, and only when the segment isn't itself a
         *  known city. Mirrors the non-empty `Country.pathPrefix`es on the
         *  server. */
        private val COUNTRY_PATH_SEGMENTS = setOf("uk", "de", "us", "es")
        /** Reserved custom-scheme host (the OAuth callback) — never a city. */
        private val RESERVED_SCHEME_HOSTS = setOf("auth-done")

        /**
         * Parse an App Link / custom-scheme URL into a destination, or `null`
         * when it isn't a recognisable city link (OAuth callback, unknown host,
         * unknown city). Returning `null` lets the caller no-op rather than
         * navigate somewhere wrong.
         *
         * The link resolves WITHIN a country of [cities] (the app passes the live
         * catalog's; the default is the compile-time [Cities.all]): the one its
         * URL names, else — a bare `showtimes.cc` slug, a `kinowo://` link — the
         * country [bareSlugOwners] (the catalog's copy of the server's old-owner
         * table) names, else the first in [cities]' order that answers to it, as
         * the server's `Country.bareSlugTarget` ([resolve]). A slug the web now
         * redirects (a retired page, a renamed metro —
         * [pl.kinowo.model.slugsLeadingHere]) opens the city answering at it, as
         * the server's 301 would have sent a browser.
         *
         * [versionTokensOfCountry] answers, for the resolved country, the pair its
         * version filter can match — `OmU`/`DF` in Germany, `NAP`/`DUB` in
         * Poland — and `?lang=` is accepted only from it. The app passes the live
         * catalog's lookup ([pl.kinowo.model.Catalog.versionTokensOfCountry]); the
         * default is Poland's pair, the one every link was checked against before
         * the catalog carried the field.
         */
        fun parse(
            url: String,
            cities: List<City> = Cities.all,
            bareSlugOwners: Map<String, String> = emptyMap(),
            versionTokensOfCountry: (countryCode: String) -> VersionTokens = { VersionTokens.POLAND },
            genreSpellings: GenreSpellings = GenreSpellings(),
        ): DeepLink? {
            // Split the query (and any fragment) off the raw string BEFORE
            // handing the base to java.net.URI. The single-arg URI(String)
            // constructor is strict — it throws URISyntaxException on a literal
            // space or other un-percent-encoded character. MIUI/Xiaomi delivers
            // App Links with the query already percent-DECODED (so
            // `?title=Minionki i straszydła` arrives with literal spaces), which
            // made the strict parse throw → parse returned null → the film page
            // never opened. We parse the query ourselves below; parseQuery
            // decodes %XX and leaves already-literal chars intact, so it handles
            // both the encoded and the decoded delivery. The base (scheme / host
            // / path: a city slug + optional "movie") is always ASCII here, so
            // URI parses it fine.
            val withoutFragment = url.substringBefore("#")
            val base = withoutFragment.substringBefore("?")
            val rawQuery = if (withoutFragment.contains("?")) withoutFragment.substringAfter("?") else null

            val place = placeOf(base, cities) ?: return null
            val (country, city) = resolve(place.linked, place.named, cities, bareSlugOwners) ?: return null

            val query = parseQuery(rawQuery)
            val (filmSlug, filmTitle) = filmTarget(place, query)
            return DeepLink(city, filmTitle, filmSlug, DeepLinkFilters.from(query, versionTokensOfCountry(country), genreSpellings), country)
        }

        private fun placeOf(base: String, cities: List<City>): Place? {
            val uri = try {
                URI(base)
            } catch (_: URISyntaxException) {
                return null
            }
            val scheme = uri.scheme?.lowercase() ?: return null
            val host = uri.host?.lowercase() ?: return null
            return when (scheme) {
                "https", "http" -> webPlace(host, uri.rawPath, cities.map { it.slug }.toSet())
                "kinowo" -> schemePlace(host, uri.rawPath)
                else -> null
            }
        }

        /** The `(slug, title)` of the film a link opens, each `null` when absent.
         *  `movie` is the current spelling; `film` was its address before the rename and
         *  is still minted by installed app builds and every link shared before it, so
         *  both open the detail screen (the server 301s the old one, but an App Link
         *  never reaches the server). `/movie/{slug}` is the canonical form,
         *  `/movie?title=…` the legacy one; both are parsed, so a link from an older
         *  build, or saved from the web before the switch, still opens the film. */
        private fun filmTarget(place: Place, query: List<Pair<String, String>>): Pair<String?, String?> {
            val isFilm = place.trailing.firstOrNull().let { it == "movie" || it == "film" }
            if (!isFilm) return null to null
            val slug = place.trailing.getOrNull(1)?.takeIf { it.isNotEmpty() }
            val title = query.firstOrNull { it.first == "title" }?.second?.takeIf { it.isNotEmpty() }
            return slug to title
        }

        /** Where a link points before the catalog is asked: the slug it names, the
         *  path segments that follow it and the country the URL itself names, where
         *  it names one. */
        private class Place(val linked: String, val trailing: List<String>, val named: String?)

        private fun webPlace(host: String, rawPath: String?, slugs: Set<String>): Place? {
            if (host !in WEB_HOSTS) return null
            val raw = pathSegments(rawPath)
            val first = raw.firstOrNull()
            val countrySegment = first in COUNTRY_PATH_SEGMENTS && (first !in slugs || raw.size > 1)
            val named = if (countrySegment) first else if (host.endsWith("kinowo.net")) "pl" else null
            val segments = if (countrySegment) raw.drop(1) else raw
            return Place(segments.firstOrNull() ?: return null, segments.drop(1), named)
        }

        private fun schemePlace(host: String, rawPath: String?): Place? =
            if (host in RESERVED_SCHEME_HOSTS) null else Place(host, pathSegments(rawPath), null)

        /** `(country, city slug)` for a link's [slug]: within the country the URL
         *  [named], else the one [owners] (the server's old-owner table) names,
         *  else the first in [cities]' order that answers to it. A country answers
         *  as a city, or through another of its slugs ([slugsLeadingHere]: a retired
         *  page, a town, a qualified slug), which opens the city the server's 301
         *  would send a browser to. */
        fun resolve(
            slug: String,
            named: String?,
            cities: List<City>,
            owners: Map<String, String> = emptyMap(),
        ): Pair<String, String>? {
            fun answer(code: String): Pair<String, String>? {
                val own = cities.filter { it.country == code }
                if (own.any { it.slug == slug }) return code to slug
                return own.firstOrNull { slug in it.slugsLeadingHere }?.let { code to it.slug }
            }
            (named ?: owners[slug])?.let { return answer(it) }
            return cities.map { it.country }.distinct().firstNotNullOfOrNull(::answer)
        }

        private fun pathSegments(rawPath: String?): List<String> =
            rawPath.orEmpty().split("/").filter { it.isNotEmpty() }.map(::decode)

        /** Decoded (name, value) pairs, repeats preserved (the multi-value
         *  filters rely on order/repetition). */
        private fun parseQuery(rawQuery: String?): List<Pair<String, String>> =
            rawQuery.orEmpty().split("&").filter { it.isNotEmpty() }.map { pair ->
                val i = pair.indexOf('=')
                if (i < 0) decode(pair) to "" else decode(pair.substring(0, i)) to decode(pair.substring(i + 1))
            }

        /** Percent-decode, preserving a literal `+` (the web encodes spaces as
         *  `%20`, never `+`, so matching iOS's URLComponents — which leaves `+`
         *  alone — keeps a title containing `+` intact). */
        private fun decode(s: String): String =
            URLDecoder.decode(s.replace("+", "%2B"), "UTF-8")
    }
}

/** What a link says of the IMAX-only filter: no `imax` param (leave the user's choice alone), `imax=1`, or any other value. */
enum class ImaxParam { Absent, On, Off }

/**
 * The filter state a link carries, decoded from the query the web's
 * `buildShareURL()` emits. Scalar axes map straight onto the app's filter
 * state; the multi-value axes (country/genre/director/cast) and `cinema` are
 * stored as the web emits them — the INCLUSION set of values to KEEP — and
 * converted to the app's exclusion model via [excluded] once the repertoire
 * (hence the value universe) is known.
 */
data class DeepLinkFilters(
    val date: DateFilter? = null,
    val query: String? = null,
    val dimension: String? = null,   // "2D" | "3D"
    val language: String? = null,    // one of the linked country's version tokens ("NAP" | "DUB" in Poland)
    val imax: ImaxParam = ImaxParam.Absent,
    val fromHour: Int? = null,
    val fromMinute: Int? = null,
    val sort: SortOption? = null,
    val includedCountries: List<String> = emptyList(),
    val includedGenres: List<String> = emptyList(),
    val includedDirectors: List<String> = emptyList(),
    val includedCast: List<String> = emptyList(),
    /** `null` = the `cinema` param was absent (leave the user's cinema choice
     *  alone); non-null = the explicit set of ENABLED cinemas to keep. */
    val enabledCinemas: List<String>? = null,
) {
    val isEmpty: Boolean get() = this == EMPTY

    /** The [FormatFilter] these scalar axes describe. Absent axes fall back to
     *  [base] so a `?dim=2D` link doesn't wipe an unrelated axis. */
    fun formatFilter(base: FormatFilter = FormatFilter.EMPTY): FormatFilter =
        base.copy(
            dimension = dimension ?: base.dimension,
            language = language ?: base.language,
            imax = when (imax) {
                ImaxParam.Absent -> base.imax
                ImaxParam.On -> ImaxFilter.Only
                ImaxParam.Off -> ImaxFilter.All
            },
            fromHour = fromHour ?: base.fromHour,
            fromMinute = fromHour?.let { fromMinute ?: 0 } ?: base.fromMinute,
        )

    /** Convert one INCLUSION list (values to keep) into the app's EXCLUSION set
     *  given the full universe of values in the loaded repertoire. An empty
     *  keep-list means "no constraint" → no exclusions. */
    fun excluded(included: List<String>, universe: Set<String>): Set<String> =
        if (included.isEmpty()) emptySet() else universe - included.toSet()

    /** Cinemas to DISABLE: every known cinema not in the enabled list. `null`
     *  when the `cinema` param was absent (don't touch the choice). */
    fun disabledCinemas(allCinemas: Set<String>): Set<String>? {
        val enabled = enabledCinemas ?: return null
        return allCinemas - enabled.toSet()
    }

    companion object {
        val EMPTY = DeepLinkFilters()

        private val ISO_DATE = Regex("""^\d{4}-\d{2}-\d{2}$""")

        /** [versionTokens] is the pair `?lang=` may take — the linked country's;
         *  anything else is dropped like any other garbage value. [genreSpellings]
         *  reads each `?genre=` as every spelling of its genre. */
        fun from(
            query: List<Pair<String, String>>,
            versionTokens: VersionTokens = VersionTokens.POLAND,
            genreSpellings: GenreSpellings = GenreSpellings(),
        ): DeepLinkFilters {
            val params = QueryParams(query)
            val from = params.value("from")?.let(::parseFrom)
            return DeepLinkFilters(
                date = params.value("date")?.let(::parseDate),
                query = params.value("q"),
                dimension = params.value("dim")?.takeIf { it == "2D" || it == "3D" },
                language = params.value("lang")?.takeIf { it in versionTokens.accepted },
                imax = if (!params.has("imax")) ImaxParam.Absent else if (params.value("imax") == "1") ImaxParam.On else ImaxParam.Off,
                fromHour = from?.first,
                fromMinute = from?.second,
                sort = params.value("sort")?.let { v -> SortOption.entries.firstOrNull { it.name.equals(v, ignoreCase = true) } },
                includedCountries = params.all("country"),
                includedGenres = genreSpellings.expanded(params.all("genre")),
                includedDirectors = params.all("director"),
                includedCast = params.all("cast"),
                enabledCinemas = if (params.has("cinema")) params.all("cinema") else null,
            )
        }

        private fun parseDate(value: String): DateFilter? = when (value) {
            "today" -> DateFilter.Today
            "tomorrow" -> DateFilter.Tomorrow
            "week" -> DateFilter.Week
            "anytime" -> DateFilter.Anytime
            else -> if (ISO_DATE.matches(value)) DateFilter.Specific(value) else null
        }

        private fun parseFrom(value: String): Pair<Int, Int>? {
            val parts = value.split(":")
            if (parts.size != 2) return null
            val h = parts[0].toIntOrNull() ?: return null
            val m = parts[1].toIntOrNull() ?: return null
            return if (h in 0..23 && m in 0..59) h to m else null
        }
    }
}

/** A link's decoded query: the first non-empty value of a key, or every value of it. */
private class QueryParams(private val query: List<Pair<String, String>>) {
    fun value(key: String): String? =
        query.firstOrNull { it.first == key }?.second?.takeIf { it.isNotEmpty() }

    /** Repeated params AND legacy comma-lists both flatten to one set. */
    fun all(key: String): List<String> =
        query.filter { it.first == key }.flatMap { it.second.split(",") }.filter { it.isNotEmpty() }

    fun has(key: String): Boolean = query.any { it.first == key }
}
