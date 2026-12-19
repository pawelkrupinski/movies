package pl.kinowo.data

import pl.kinowo.model.Catalog

/** The catalog the app starts from and the ETag its first conditional GET sends: the last persisted fetch, else the
 *  bundled seed (whose own ETag makes the first fetch a 304 when the build is current), else the compile-time fallback. */
internal data class CatalogStart(val catalog: Catalog, val etag: String?) {
    companion object {
        fun of(cached: CatalogCache.Cached?, seedJson: String?): CatalogStart {
            if (cached != null) return CatalogStart(Catalog.parseBody(cached.body) ?: Catalog.fallback, cached.etag)
            val seed = seedJson?.let { Catalog.parseSeed(it) } ?: return CatalogStart(Catalog.fallback, null)
            return CatalogStart(seed.second, seed.first)
        }
    }
}
