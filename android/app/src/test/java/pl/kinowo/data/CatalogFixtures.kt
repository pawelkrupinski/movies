package pl.kinowo.data

/** The recorded catalog JSON the catalog tests parse: the UK's fetch body and Poland's bundled seed. */
object CatalogFixtures {
    const val UkBody =
        """{"countries":[{"code":"uk","name":"United Kingdom","baseUrl":"https://uk.showtimes.cc","language":"en","brand":"Showtimes"}],"cities":[{"slug":"london","name":"London","lat":51.5,"lon":-0.1,"country":"uk"}]}"""

    private const val PlCatalog =
        """{"countries":[{"code":"pl","name":"Polska","baseUrl":"https://kinowo.net","language":"pl","brand":"Kinowo"}],"cities":[{"slug":"poznan","name":"Poznań","lat":52.4,"lon":16.9,"country":"pl"}]}"""

    /** Poland's bundled seed: the catalog under the [etag] it was fetched with (JSON-escaped quotes, as bundled). */
    fun plSeed(etag: String): String = """{"etag":"\"$etag\"","catalog":$PlCatalog}"""
}
