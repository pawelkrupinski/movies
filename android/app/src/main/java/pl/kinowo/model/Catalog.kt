package pl.kinowo.model

import kotlinx.serialization.Serializable
import kotlinx.serialization.json.JsonElement
import kotlinx.serialization.json.JsonObject
import kotlinx.serialization.json.JsonTransformingSerializer
import pl.kinowo.net.LenientJson

/** A city's name and the code of the country it is read in. */
data class CurrentCity(val name: String, val countryCode: String)

/**
 * The live country + city catalog the app runs off — fetched from `/api/catalog`,
 * seeded from the bundled snapshot, and queried by the pickers / nearest-city
 * gate (via the `List<City>` / `List<Country>` extensions). Pure data + parsing;
 * the I/O lives in `CatalogRepository`.
 */
data class Catalog(
    val countries: List<Country>,
    val cities: List<City>,
    /** The server's old-owner table: which country a link naming none means. */
    val bareSlugOwners: Map<String, String> = emptyMap(),
    /** The server's genre table: what a link's `?genre=` spelling means. */
    val genreSpellings: GenreSpellings = GenreSpellings(),
    /** Timezone ids the decoded document names that this platform's zone data does not know, each once: a fallback
     *  zone stands in for them, so whoever adopts the catalog reports them. */
    val unknownTimezones: List<String> = emptyList(),
) {
    /** The version-filter pair of [countryCode] — what a deep link's `?lang=` is
     *  validated against, the pair being the linked city's country's own. */
    fun versionTokensOfCountry(countryCode: String): VersionTokens =
        countries.selected(countryCode).versionTokens

    /** The city the Filtry sheet names as current: the one picked in the stored country (the country's default when
     *  none, or the app's when the country is unknown), as a name plus the country it was read in. */
    fun currentCity(selectedCountryCode: String?, selectedSlug: String?): CurrentCity {
        val countryCode = Country.normalizeCode(selectedCountryCode) ?: Country.default.code
        val inCountry = cities.sortedForPicker(countryCode)
        val city = inCountry.firstOrNull { it.slug == selectedSlug } ?: cities.defaultCity(countryCode) ?: Cities.DEFAULT
        return CurrentCity(city.name, countryCode)
    }

    companion object {
        /** Compile-time fallback — used only if the bundled seed ever fails to
         *  decode (it always ships and is guard-tested), so effectively never. */
        val fallback = Catalog(Country.all, Cities.all)

        /** Parse a `/api/catalog` 200 body (`{countries,cities}`), or null on error. */
        fun parseBody(body: String): Catalog? = try {
            LenientJson.decodeFromString<CatalogBody>(body).toCatalog()
        } catch (_: IllegalArgumentException) { // what an undecodable document throws (SerializationException)
            null
        }

        /** Parse the bundled seed (`{etag,catalog}`) → (etag, catalog), or null. */
        fun parseSeed(seed: String): Pair<String, Catalog>? = try {
            val e = LenientJson.decodeFromString<CatalogEnvelope>(seed)
            e.etag to e.catalog.toCatalog()
        } catch (_: IllegalArgumentException) {
            null
        }
    }
}

/** The `/api/catalog` response body (and the `catalog` field of the seed);
 *  `bareSlugOwners` and `genres` are absent from an older server's. */
@Serializable
data class CatalogBody(
    val countries: List<CountryDto>,
    val cities: List<@Serializable(with = CatalogCitySerializer::class) City>,
    val bareSlugOwners: Map<String, String>? = null,
    val genres: Map<String, List<String>>? = null,
) {
    fun toCatalog() = Catalog(
        countries.map { it.toCountry() }, cities, bareSlugOwners.orEmpty(), GenreSpellings(genres.orEmpty()),
        unknownTimezones = (countries.mapNotNull { it.timezone } + cities.mapNotNull { it.timezone })
            .distinct()
            .filter { zoneNamed(it) == null },
    )
}

/**
 * The catalog's genre table (`/api/catalog`'s `genres`: each master genre's id ->
 * every spelling the server folds into it, its display names first). A link the
 * web minted while venues printed their own spelling (`?genre=przygoda`) would
 * 301 on the web onto the deployment's name ("Przygodowy"), but a link the app
 * claims never reaches that redirect: read through this table it keeps every
 * spelling of its genre, so it matches the served name. Matched
 * case-insensitively, as the server does. Empty (an older server's catalog):
 * every link value is taken as it is. Mirrors iOS `GenreSpellings`.
 */
data class GenreSpellings(val byId: Map<String, List<String>> = emptyMap()) {
    private val idOf: Map<String, String> =
        byId.flatMap { (id, spellings) -> spellings.map { it.lowercase() to id } }.toMap()

    /** [linked], each value followed by the other spellings of its genre; a value
     *  no genre claims stays as it is. */
    fun expanded(linked: List<String>): List<String> =
        linked.flatMap { value -> listOf(value) + idOf[value.lowercase()]?.let { byId[it] }.orEmpty() }.distinct()
}

/**
 * A catalog city keyed by its PAGE slug: the wire's `pageSlug` — the city's own
 * slug on its own country, which every URL, saved selection and (country, slug)
 * lookup in this build uses — becomes [City.slug]. The catalog's `slug` is
 * unique across countries for installed builds from before slugs were per
 * country (`york-north-yorkshire` for the UK's York, Pennsylvania's being `york`).
 *
 * TEMPORARY: the fallback to `slug` (no `pageSlug`) is for a server older than
 * the field; drop this with the server's `models.LegacySlugOwners` once the
 * 2.0.11 builds are gone and `slug` is the page slug again.
 */
object CatalogCitySerializer : JsonTransformingSerializer<City>(City.serializer()) {
    override fun transformDeserialize(element: JsonElement): JsonElement {
        val city = element as? JsonObject ?: return element
        val pageSlug = city["pageSlug"] ?: return element
        return JsonObject(city - "pageSlug" + ("slug" to pageSlug))
    }
}

/** The bundled seed shape: `{"etag":<server ETag>,"catalog":<body>}`. */
@Serializable
data class CatalogEnvelope(val etag: String, val catalog: CatalogBody)
