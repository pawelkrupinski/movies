package pl.kinowo.data

import android.util.Log
import pl.kinowo.net.KinowoApi
import pl.kinowo.runCatchingCancellable
import kotlinx.coroutines.flow.MutableStateFlow
import kotlinx.coroutines.flow.StateFlow
import kotlinx.coroutines.flow.asStateFlow
import pl.kinowo.model.Catalog
import pl.kinowo.net.CatalogApi

/**
 * The country/city catalog the app runs off. Seeded from the bundled snapshot
 * ([seedJson], shipped in the distro), refreshed on each open with a conditional
 * GET (`If-None-Match`), and persisted so a relaunch starts from the last fetch.
 * Publishes [catalog] for the UI to collect.
 *
 * Preference order at construction: the last persisted fetch, else the bundled
 * seed (which also supplies the ETag for the FIRST conditional GET — a 304 when
 * the build is current), else the compile-time fallback.
 */
class CatalogRepository(
    private val api: CatalogApi,
    private val cache: CatalogCache,
    seedJson: String?,
) {
    private val _catalog: MutableStateFlow<Catalog>
    val catalog: StateFlow<Catalog> get() = _catalog.asStateFlow()
    private var etag: String?

    init {
        val start = CatalogStart.of(cache.load(), seedJson)
        start.undecodable?.let { Log.e("CatalogRepository", "undecodable $it") }
        _catalog = MutableStateFlow(start.catalog)
        etag = start.etag
        reportUnknownTimezones(start.catalog)
    }

    /** Revalidate against the server. A 304 keeps the current catalog (no body);
     *  a 200 replaces + persists it. Any failure (offline/transient) is swallowed
     *  so whatever is loaded (persisted, seed, or fallback) stands. */
    suspend fun reload() {
        runCatchingCancellable { apply(api.fetchCatalog(etag)) }
    }

    private fun apply(answer: KinowoApi.FetchedCatalog) {
        val refresh = CatalogRefresh.of(answer) ?: return reportUnkept(answer)
        _catalog.value = refresh.catalog
        etag = refresh.etag
        reportUnknownTimezones(refresh.catalog)
        cache.save(refresh.body, refresh.etag)
    }

    private fun reportUnknownTimezones(catalog: Catalog) {
        if (catalog.unknownTimezones.isEmpty()) return
        Log.e("CatalogRepository", "unknown timezone ids in the catalog: ${catalog.unknownTimezones.joinToString()}")
    }

    /** An answer nothing was kept from is an error only when it carried a document. */
    private fun reportUnkept(answer: KinowoApi.FetchedCatalog) {
        if (CatalogRefresh.hasDocument(answer)) Log.e("CatalogRepository", "undecodable catalog answer")
    }
}
