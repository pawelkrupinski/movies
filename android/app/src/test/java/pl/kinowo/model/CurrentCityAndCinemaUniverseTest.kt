package pl.kinowo.model

import org.junit.Assert.assertEquals
import org.junit.Assert.assertNull
import org.junit.Test
import pl.kinowo.auth.UserProfile

/** The small pure choices the Filtry sheet makes before it draws. */
class CurrentCityAndCinemaUniverseTest {
    private val catalog = Catalog.fallback

    @Test
    fun theSelectedCityOfTheStoredCountryIsCurrent() {
        val poznan = catalog.cities.first { it.slug == "poznan" }
        assertEquals(CurrentCity(poznan.name, "pl"), catalog.currentCity("pl", "poznan"))
    }

    @Test
    fun noSelectionFallsBackToTheCountrysDefaultCity() {
        val current = catalog.currentCity("pl", null)
        assertEquals("pl", current.countryCode)
        assertEquals(catalog.cities.defaultCity("pl")?.name, current.name)
    }

    @Test
    fun anUnknownCountryReadsInTheAppsDefaultCountry() {
        assertEquals(Country.default.code, catalog.currentCity(null, null).countryCode)
    }

    @Test
    fun aLoadedCatalogIsTheCinemaUniverseElseThePresentCinemasElseNothing() {
        val loaded = CinemaCatalog(listOf("A", "B"))
        assertEquals(loaded, loaded.withFallbackTo(listOf("C")))
        assertEquals(CinemaCatalog(listOf("C")), CinemaCatalog().withFallbackTo(listOf("C")))
        assertNull(CinemaCatalog().withFallbackTo(emptyList()))
    }

    @Test
    fun onlyASplitCityNotYetAskedAwaitsItsAreaPick() {
        val split = CinemaCatalog(listOf("A"), listOf(CinemaArea("North", "n", listOf("A"))))
        assertEquals("london", split.cityAwaitingAreaPick("london", emptySet()))
        assertNull(split.cityAwaitingAreaPick("london", setOf("london")))
        assertNull(split.cityAwaitingAreaPick(null, emptySet()))
        assertNull(CinemaCatalog(listOf("A")).cityAwaitingAreaPick("poznan", emptySet()))
    }

    @Test
    fun anAccountReadsAsItsBestNameDownToTheProvider() {
        assertEquals("Ann", UserProfile("Ann", "a@x", provider = "google").label)
        assertEquals("a@x", UserProfile(null, "a@x", provider = "google").label)
        assertEquals("google", UserProfile(provider = "google").label)
    }
}
