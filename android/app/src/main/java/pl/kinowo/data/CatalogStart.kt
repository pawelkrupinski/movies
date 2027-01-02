package pl.kinowo.data

import pl.kinowo.model.Catalog

/** The catalog the app starts from and the ETag its first conditional GET sends: the last persisted fetch, else the
 *  bundled seed (whose own ETag makes the first fetch a 304 when the build is current), else the compile-time fallback.
 *  [undecodable] names a stored document that was there and did not parse, for the caller to report. */
internal data class CatalogStart(val catalog: Catalog, val etag: String?, val undecodable: String? = null) {
    companion object {
        fun of(cached: CatalogCache.Cached?, seedJson: String?): CatalogStart {
            if (cached != null) {
                val catalog = Catalog.parseBody(cached.body)
                    ?: return CatalogStart(Catalog.fallback, cached.etag, undecodable = "cached catalog")
                return CatalogStart(catalog, cached.etag)
            }
            if (seedJson == null) return CatalogStart(Catalog.fallback, null)
            val seed = Catalog.parseSeed(seedJson)
                ?: return CatalogStart(Catalog.fallback, null, undecodable = "bundled catalog seed")
            return CatalogStart(seed.second, seed.first)
        }
    }
}
