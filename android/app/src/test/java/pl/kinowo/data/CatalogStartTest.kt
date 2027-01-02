package pl.kinowo.data

import org.junit.Assert.assertEquals
import org.junit.Assert.assertNull
import org.junit.Test
import pl.kinowo.model.Catalog
import pl.kinowo.net.KinowoApi

/** Where the catalog starts and what a fetch of it is worth keeping, decided with no cache, network or flow. */
class CatalogStartTest {
    private val ukBody = CatalogFixtures.UkBody
    private val plSeed = CatalogFixtures.plSeed("seed")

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
        assertEquals("cached catalog", start.undecodable)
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
        assertEquals(
            CatalogStart(Catalog.fallback, null, undecodable = "bundled catalog seed"),
            CatalogStart.of(null, "not json"),
        )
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
