package pl.kinowo.data

import android.content.Context
import android.util.Log
import java.io.File

/**
 * Durable on-disk persistence of the last fetched catalog: the raw
 * `{countries,cities}` body plus its ETag. So a relaunch starts from the last
 * fetch (not the bundled seed), and the first fetch revalidates with the
 * persisted ETag (a 304 when nothing changed).
 *
 * Written under `filesDir` (not the evictable cache dir) so it survives storage
 * pressure — the mirror of iOS persisting to `UserDefaults`.
 */
class CatalogCache(dir: File) {
    data class Cached(val body: String, val etag: String)

    companion object {
        /** The app's durable one: under `filesDir`, which the OS does not evict. */
        fun inAppFiles(context: Context): CatalogCache = CatalogCache(context.filesDir)

        /** The catalog snapshot bundled in the APK's assets, or null when it cannot be read. */
        fun bundledSeed(context: Context): String? = runCatching {
            context.assets.open("catalog-seed.json").bufferedReader().use { it.readText() }
        }.onFailure { Log.e(TAG, "unreadable bundled catalog seed", it) }.getOrNull()

        private const val TAG = "CatalogCache"
    }

    private val bodyFile = File(dir, "catalog-body.json")
    private val etagFile = File(dir, "catalog-etag.txt")

    fun load(): Cached? = runCatching {
        if (bodyFile.exists() && etagFile.exists()) Cached(bodyFile.readText(), etagFile.readText()) else null
    }.onFailure { Log.w(TAG, "unreadable cached catalog, fetching anew", it) }.getOrNull()

    fun save(body: String, etag: String?) {
        runCatching {
            bodyFile.writeText(body)
            if (etag != null) etagFile.writeText(etag)
        }.onFailure { Log.e(TAG, "failed to write the catalog cache", it) }
    }
}
