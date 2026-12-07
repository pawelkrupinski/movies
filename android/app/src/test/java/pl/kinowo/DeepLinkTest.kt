package pl.kinowo

import org.junit.Assert.assertEquals
import org.junit.Assert.assertFalse
import org.junit.Assert.assertNull
import org.junit.Assert.assertTrue
import org.junit.Test
import pl.kinowo.deeplink.DeepLink
import pl.kinowo.deeplink.ImaxParam
import pl.kinowo.filter.DateFilter
import pl.kinowo.filter.FormatFilter
import pl.kinowo.filter.SortOption
import pl.kinowo.model.VersionTokens
import pl.kinowo.model.City

/**
 * [DeepLink.parse] is the inverse of the web's `buildShareURL()`: every
 * kinowo.net URL the site produces must round back into the right city /
 * film / filter state, and anything that ISN'T a city link (OAuth callbacks,
 * unknown hosts, foreign paths) must be rejected so the activity no-ops.
 */
class DeepLinkTest {

    /** One city per slug in [country], standing in for the live catalog's rows
     *  of a country the compile-time `Cities.all` doesn't ship. */
    private fun catalog(country: String, vararg slugs: String): List<City> =
        slugs.map { City(it, it, 0.0, 0.0, country) }

    // MARK: city + film identity

    @Test fun cityListingLink() {
        val dl = DeepLink.parse("https://kinowo.net/poznan/")!!
        assertEquals("poznan", dl.citySlug)
        assertNull(dl.filmTitle)
        assertTrue(dl.filters.isEmpty)
    }

    @Test fun filmDetailSlugLink() {
        // The canonical form the site and the app both mint now.
        val dl = DeepLink.parse("https://kinowo.net/warszawa/movie/oppenheimer")!!
        assertEquals("warszawa", dl.citySlug)
        assertEquals("oppenheimer", dl.filmSlug)
        assertNull(dl.filmTitle)
    }

    @Test fun preRenameFilmSegmentStillOpensTheDetailScreen() {
        // `/film` was the address before the rename to `/movie`, and it is what
        // every link shared before it — and every installed app build's share
        // button — still mints. The server 301s it, but an App Link is handed to
        // the app without ever reaching the server, so the parser is the only
        // thing standing between an old link and a no-op open.
        val slug = DeepLink.parse("https://kinowo.net/warszawa/film/oppenheimer")!!
        assertEquals("warszawa", slug.citySlug)
        assertEquals("oppenheimer", slug.filmSlug)

        val title = DeepLink.parse("kinowo://poznan/film?title=Oppenheimer")!!
        assertEquals("poznan", title.citySlug)
        assertEquals("Oppenheimer", title.filmTitle)
    }

    @Test fun filmDetailSlugLinkOnTheCustomScheme() {
        val dl = DeepLink.parse("kinowo://poznan/movie/diuna-czesc-druga")!!
        assertEquals("poznan", dl.citySlug)
        assertEquals("diuna-czesc-druga", dl.filmSlug)
    }

    @Test fun bareFilmPathIsNeitherSlugNorTitle() {
        val dl = DeepLink.parse("https://kinowo.net/warszawa/movie")!!
        assertNull(dl.filmSlug)
        assertNull(dl.filmTitle)
    }

    @Test fun filmDetailLink() {
        // The legacy form: still parsed, because links shared before the switch
        // — and by app builds still in the wild — carry it.
        val dl = DeepLink.parse("https://kinowo.net/warszawa/movie?title=Oppenheimer")!!
        assertEquals("warszawa", dl.citySlug)
        assertEquals("Oppenheimer", dl.filmTitle)
        assertNull(dl.filmSlug)
    }

    @Test fun filmDetailDecodesEncodedTitle() {
        val dl = DeepLink.parse("https://kinowo.net/wroclaw/movie?title=Lilo%20%26%20Stitch")!!
        assertEquals("Lilo & Stitch", dl.filmTitle)
    }

    @Test fun filmDetailParsesEncodedPolishTitle() {
        val dl = DeepLink.parse("https://kinowo.net/poznan/movie?title=Minionki%20i%20straszyd%C5%82a")!!
        assertEquals("poznan", dl.citySlug)
        assertEquals("Minionki i straszydła", dl.filmTitle)
    }

    // MIUI/Xiaomi hands the activity the App Link with the query already
    // percent-DECODED, so it arrives with literal spaces (and raw Polish chars).
    // The strict java.net.URI(String) constructor threw URISyntaxException on
    // those → parse returned null → the film page never opened (the app stayed
    // on the current/main screen). parse() must tolerate the decoded delivery.
    @Test fun filmDetailParsesTitleDeliveredDecoded() {
        val dl = DeepLink.parse("https://kinowo.net/poznan/movie?title=Minionki i straszydła")!!
        assertEquals("poznan", dl.citySlug)
        assertEquals("Minionki i straszydła", dl.filmTitle)
    }

    @Test fun filmDetailParsesTitleDeliveredDecodedCustomScheme() {
        val dl = DeepLink.parse("kinowo://poznan/movie?title=Minionki i straszydła")!!
        assertEquals("poznan", dl.citySlug)
        assertEquals("Minionki i straszydła", dl.filmTitle)
    }

    @Test fun customSchemeCityAndFilm() {
        assertEquals("poznan", DeepLink.parse("kinowo://poznan/")!!.citySlug)
        assertEquals("Wicked", DeepLink.parse("kinowo://krakow/movie?title=Wicked")!!.filmTitle)
    }

    // MARK: rejection

    @Test fun rejectsOAuthCallback() {
        assertNull(DeepLink.parse("kinowo://auth-done?code=abc"))
        assertNull(DeepLink.parse("https://kinowo.net/auth/google/callback?code=abc"))
    }

    @Test fun aRetiredCitysLinkOpensTheCityThatHoldsItNow() {
        // The web 301s `/miedzyrzec-podlaski/…` onto Biała Podlaska, but an App
        // Link never reaches that redirect: the catalog names the former slug on
        // its successor, and the link opens there.
        val catalog = pl.kinowo.model.Catalog.parseBody(
            """{"countries":[],"cities":[{"slug":"biala-podlaska","name":"Biała Podlaska i okolice","lat":52.0,"lon":23.1,"country":"pl","formerSlugs":["miedzyrzec-podlaski"]}]}""",
        )!!
        val dl = DeepLink.parse("https://kinowo.net/miedzyrzec-podlaski/movie/oppenheimer?date=tomorrow", catalog.cities)!!
        assertEquals("biala-podlaska", dl.citySlug)
        assertEquals("oppenheimer", dl.filmSlug)
        assertEquals(DateFilter.Tomorrow, dl.filters.date)
        // A slug nobody ever answered at is still no city.
        assertNull(DeepLink.parse("https://kinowo.net/nowhere/", catalog.cities))
    }

    /** Every country owns its slugs: the link's path segment picks the country,
     *  and a slug two countries share opens the one the URL names. */
    @Test fun aSharedSlugOpensTheCountryTheLinkNames() {
        val cities = listOf(
            City("york", "York", 53.96, -1.08, "uk"),
            City("kent", "Kent", 47.38, -122.23, "us"),
            City("chatham", "Chatham area", 51.37, 0.53, "uk", formerSlugs = listOf("kent")),
            City("york", "York", 39.96, -76.73, "us"),
        )
        val us = DeepLink.parse("https://showtimes.cc/us/york/movie/dune", cities = cities)!!
        assertEquals("us", us.countryCode)
        assertEquals("york", us.citySlug)
        assertEquals("uk", DeepLink.parse("https://showtimes.cc/uk/york/", cities = cities)!!.countryCode)
        // A slug that is one country's live city and another's former one opens the country the URL names.
        assertEquals("kent", DeepLink.parse("https://showtimes.cc/us/kent/", cities = cities)!!.citySlug)
        val ukKent = DeepLink.parse("https://showtimes.cc/uk/kent/", cities = cities)!!
        assertEquals("chatham", ukKent.citySlug)
        assertEquals("uk", ukKent.countryCode)
        // A slug the named country does not have is no city, whoever else has it.
        assertNull(DeepLink.parse("https://showtimes.cc/de/york/", cities = cities))
        // The version pair is the resolved country's.
        val pairs = { code: String -> if (code == "us") VersionTokens("SUB", "DUB") else VersionTokens("OmU", "DF") }
        assertEquals("SUB", DeepLink.parse("https://showtimes.cc/us/york/?lang=SUB", cities = cities,
                                           versionTokensOfCountry = pairs)!!.filters.language)
    }

    @Test fun rejectsUnknownCityHostAndScheme() {
        assertNull(DeepLink.parse("https://kinowo.net/uptime"))
        assertNull(DeepLink.parse("https://kinowo.net/nieznane-miasto/"))
        assertNull(DeepLink.parse("https://evil.example.com/poznan/"))
        assertNull(DeepLink.parse("mailto:hi@kinowo.net"))
    }

    @Test fun emptyTitleParamIsNoFilm() {
        assertNull(DeepLink.parse("https://kinowo.net/poznan/movie?title=")!!.filmTitle)
    }

    @Test fun ukCountrySegmentOpensInApp() {
        val dl = DeepLink.parse("https://showtimes.cc/uk/london/movie?title=Wicked")!!
        assertEquals("london", dl.citySlug)
        assertEquals("Wicked", dl.filmTitle)
    }

    @Test fun deCountrySegmentOpensInApp() {
        // No German city ships in the compile-time `Cities.all` fallback (they
        // arrive via the live catalog), so pass catalog rows the way
        // `handleDeepLink` passes `countryCatalog.value.cities`.
        val dl = DeepLink.parse("https://showtimes.cc/de/berlin/", catalog("de", "berlin"))!!
        assertEquals("berlin", dl.citySlug)
        assertEquals("de", dl.countryCode)
    }

    @Test fun usCountrySegmentOpensInApp() {
        // Like Germany's, the US regions arrive via the live catalog rather than
        // the compile-time `Cities.all`, so pass catalog rows.
        val dl = DeepLink.parse("https://showtimes.cc/us/california/movie/wicked", catalog("us", "california"))!!
        assertEquals("california", dl.citySlug)
        assertEquals("wicked", dl.filmSlug)
    }

    @Test fun esCountrySegmentOpensInApp() {
        // Spain's cities arrive via the live catalog too, so pass catalog rows
        // the way the German and US cases do.
        val dl = DeepLink.parse("https://showtimes.cc/es/madrid/movie/la-odisea", catalog("es", "madrid"))!!
        assertEquals("madrid", dl.citySlug)
        assertEquals("la-odisea", dl.filmSlug)
    }

    /** The subdomains the Showtimes countries used to answer on are gone — they
     *  stop serving outright rather than redirecting, so a link to one must not
     *  be claimed by the app either. */
    @Test fun retiredCountrySubdomainIsRejected() {
        assertNull(DeepLink.parse("https://uk.showtimes.cc/london/"))
        assertNull(DeepLink.parse("https://de.showtimes.cc/berlin/", catalog("de", "berlin")))
    }

    /** The country segment is dropped only when it ISN'T also a known city, so
     *  a one-segment link keeps its city. */
    @Test fun countrySegmentStrippingLeavesAOneSegmentLinkAlone() {
        val dl = DeepLink.parse("https://kinowo.net/poznan/movie/oppenheimer")!!
        assertEquals("poznan", dl.citySlug)
        assertEquals("oppenheimer", dl.filmSlug)
        assertEquals("us", DeepLink.parse("https://showtimes.cc/us/", catalog("pl", "us"))!!.citySlug)
    }

    /** `showtimes.cc/` is the country picker: no city, nothing to open. */
    @Test fun frontDoorIsNotACityLink() {
        assertNull(DeepLink.parse("https://showtimes.cc/"))
    }

    // MARK: scalar filters

    @Test fun scalarFilters() {
        val f = DeepLink.parse("https://kinowo.net/poznan/?date=tomorrow&q=duna&dim=2D&lang=NAP&imax=1&from=18:30&sort=rating")!!.filters
        assertEquals(DateFilter.Tomorrow, f.date)
        assertEquals("duna", f.query)
        assertEquals("2D", f.dimension)
        assertEquals("NAP", f.language)
        assertEquals(ImaxParam.On, f.imax)
        assertEquals(ImaxParam.Off, DeepLink.parse("https://kinowo.net/poznan/?imax=0")!!.filters.imax)
        assertEquals(ImaxParam.Absent, DeepLink.parse("https://kinowo.net/poznan/?dim=2D")!!.filters.imax)
        assertEquals(18, f.fromHour)
        assertEquals(30, f.fromMinute)
        assertEquals(SortOption.RATING, f.sort)
    }

    @Test fun isoDateFilter() {
        assertEquals(DateFilter.Specific("2026-07-01"), DeepLink.parse("https://kinowo.net/poznan/?date=2026-07-01")!!.filters.date)
    }

    @Test fun formatFilterMergesOntoBase() {
        val f = DeepLink.parse("https://kinowo.net/poznan/?dim=3D")!!.filters
        val merged = f.formatFilter(FormatFilter(language = "DUB"))
        assertEquals("3D", merged.dimension)
        assertEquals("DUB", merged.language)
    }

    @Test fun rejectsGarbageScalarValues() {
        val f = DeepLink.parse("https://kinowo.net/poznan/?dim=4D&lang=XX&from=99:99&date=lolwut")!!.filters
        assertNull(f.dimension)
        assertNull(f.language)
        assertNull(f.fromHour)
        assertNull(f.date)
    }

    @Test fun langIsAcceptedFromTheLinkedCountrysOwnVersionTokens() {
        // A German share link carries the German pair; the whitelist used to be
        // Poland's, so `lang=OmU` was dropped as garbage and the link opened
        // unfiltered.
        val german = VersionTokens(subtitled = "OmU", dubbed = "DF")
        val cities = catalog("de", "berlin") + catalog("pl", "poznan")
        val tokens: (String) -> VersionTokens = { country -> if (country == "de") german else VersionTokens.POLAND }
        assertEquals("OmU", DeepLink.parse("https://showtimes.cc/de/berlin/?lang=OmU", cities, versionTokensOfCountry = tokens)!!.filters.language)
        // …and a Polish token on a German city is not the German filter's.
        assertNull(DeepLink.parse("https://showtimes.cc/de/berlin/?lang=NAP", cities, versionTokensOfCountry = tokens)!!.filters.language)
        // The default whitelist is still Poland's pair.
        assertNull(DeepLink.parse("https://kinowo.net/poznan/?lang=OmU")!!.filters.language)
    }

    // MARK: multi-value inclusion → exclusion

    @Test fun repeatedAndCommaListInclusionFlatten() {
        val repeated = DeepLink.parse("https://kinowo.net/poznan/?genre=Komedia&genre=Dramat")!!.filters
        val comma = DeepLink.parse("https://kinowo.net/poznan/?genre=Komedia,Dramat")!!.filters
        assertEquals(setOf("Komedia", "Dramat"), repeated.includedGenres.toSet())
        assertEquals(setOf("Komedia", "Dramat"), comma.includedGenres.toSet())
    }

    @Test fun inclusionConvertsToExclusionAgainstUniverse() {
        val f = DeepLink.parse("https://kinowo.net/poznan/?country=USA&country=Polska")!!.filters
        val universe = setOf("USA", "Polska", "Francja", "Niemcy")
        assertEquals(setOf("Francja", "Niemcy"), f.excluded(f.includedCountries, universe))
    }

    @Test fun emptyInclusionMeansNoExclusion() {
        val f = DeepLink.parse("https://kinowo.net/poznan/")!!.filters
        assertEquals(emptySet<String>(), f.excluded(f.includedCountries, setOf("USA", "Polska")))
    }

    @Test fun cinemaParamInvertsToDisabledSet() {
        val f = DeepLink.parse("https://kinowo.net/poznan/?cinema=Kino%20Muza&cinema=Rialto")!!.filters
        val all = setOf("Kino Muza", "Rialto", "Multikino", "Apollo")
        assertEquals(setOf("Multikino", "Apollo"), f.disabledCinemas(all))
    }

    @Test fun absentCinemaParamLeavesChoiceAlone() {
        val f = DeepLink.parse("https://kinowo.net/poznan/?dim=2D")!!.filters
        assertNull(f.enabledCinemas)
        assertNull(f.disabledCinemas(setOf("A", "B")))
    }
}
