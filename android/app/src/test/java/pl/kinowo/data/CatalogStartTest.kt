package pl.kinowo.data

import org.junit.Assert.assertEquals
import org.junit.Assert.assertNull
import org.junit.Test
import pl.kinowo.model.Catalog
import pl.kinowo.net.KinowoApi

/** Where the catalog starts and what a fetch of it is worth keeping, decided with no cache, network or flow. */
class CatalogStartTest {
    private val ukBody =
        """{"countries":[{"code":"uk","name":"United Kingdom","baseUrl":"https://uk.showtimes.cc","language":"en","brand":"Showtimes"}],"cities":[{"slug":"london","name":"London","lat":51.5,"lon":-0.1,"country":"uk"}]}"""
    private val plSeed =
        """{"etag":"\"seed\"","catalog":{"countries":[{"code":"pl","name":"Polska","baseUrl":"https://kinowo.net","language":"pl","brand":"Kinowo"}],"cities":[{"slug":"poznan","name":"Poznań","lat":52.4,"lon":16.9,"country":"pl"}]}}"""

    @Test
    fun theLastPersistedFetchBeatsTheSeed() {
        val start = CatalogStart.of(CatalogCache.Cached(ukBody, "\"uk\""), plSeed)
        assertEquals("london", start.catalog.cities.first().slug)
        assertEquals("\"uk\"", start.etag)
    }

    @Test
    fun aPersistedBodyThatNoLongerParsesFallsBackButKeepsItsEtag() {
        val start = CatalogStart.of(CatalogCache.Cached("not json", "\"old\""), plSeed)
        assertEquals(Catalog.fallback, start.catalog)
        assertEquals("\"old\"", start.etag)
    }

    @Test
    fun theSeedSuppliesTheFirstConditionalGetsEtag() {
        val start = CatalogStart.of(null, plSeed)
        assertEquals("poznan", start.catalog.cities.first().slug)
        assertEquals("\"seed\"", start.etag)
    }

    @Test
    fun withNeitherTheCompileTimeFallbackAndNoEtag() {
        assertEquals(CatalogStart(Catalog.fallback, null), CatalogStart.of(null, null))
        assertEquals(CatalogStart(Catalog.fallback, null), CatalogStart.of(null, "not json"))
    }

    @Test
    fun aFetchedBodyIsKeptWithItsEtag() {
        val refresh = CatalogRefresh.of(KinowoApi.FetchedCatalog(ukBody, "\"uk\"", notModified = false))
        assertEquals("london", refresh?.catalog?.cities?.first()?.slug)
        assertEquals(ukBody, refresh?.body)
        assertEquals("\"uk\"", refresh?.etag)
    }

    @Test
    fun aNotModifiedMissingOrUnparseableFetchKeepsNothing() {
        assertNull(CatalogRefresh.of(KinowoApi.FetchedCatalog(null, "\"x\"", notModified = true)))
        assertNull(CatalogRefresh.of(KinowoApi.FetchedCatalog(null, null, notModified = false)))
        assertNull(CatalogRefresh.of(KinowoApi.FetchedCatalog("not json", "\"x\"", notModified = false)))
    }
}
