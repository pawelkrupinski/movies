package pl.kinowo.data

import pl.kinowo.model.Catalog
import pl.kinowo.net.KinowoApi

/** A fetched catalog worth keeping: the parsed [catalog], the raw [body] to persist and the [etag] to resend. */
internal data class CatalogRefresh(val catalog: Catalog, val body: String, val etag: String?) {
    companion object {
        /** A 200 with a body: not a 304, nothing missing. */
        fun hasDocument(fetched: KinowoApi.FetchedCatalog): Boolean = !fetched.notModified && fetched.body != null

        /** Null for a 304, a missing body or one that does not parse: whatever is loaded stands. */
        fun of(fetched: KinowoApi.FetchedCatalog): CatalogRefresh? {
            if (fetched.notModified) return null
            val body = fetched.body ?: return null
            val catalog = Catalog.parseBody(body) ?: return null
            return CatalogRefresh(catalog, body, fetched.etag)
        }
    }
}
