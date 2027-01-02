package pl.kinowo.data

import android.content.Context
import android.util.Log
import kotlinx.serialization.ExperimentalSerializationApi
import kotlinx.serialization.KSerializer
import kotlinx.serialization.builtins.ListSerializer
import kotlinx.serialization.json.decodeFromStream
import kotlinx.serialization.json.encodeToStream
import pl.kinowo.net.LenientJson
import java.io.File

/**
 * On-disk cache of a JSON list payload plus the city + `Last-Modified` it was
 * fetched for, so a cold start paints instantly off disk and a warm reload of
 * the *same* city issues a conditional GET. One instance per endpoint
 * (repertoire, details). Mirrors iOS `RepertoireCache`, generalised since there
 * are now two payloads to cache.
 *
 * The cached `Last-Modified` is bound to the city it was fetched for, and that
 * binding carries MORE weight than it used to, not less. The server once
 * stamped a single global timestamp; it now stamps one PER CITY, so two cities'
 * values genuinely differ and are freely ordered against each other. Replaying
 * one city's value as `If-Modified-Since` for another draws a 304 whenever it
 * happens to be the later of the two, stranding the grid on the old city's
 * films. [lastModifiedFor] therefore only
 * hands the timestamp back for the city that produced it — a switch sends no
 * conditional header and always gets a fresh 200.
 */
@OptIn(ExperimentalSerializationApi::class) // Json.decodeFromStream / encodeToStream
class JsonListCache<T>(
    cacheDir: File,
    name: String,
    private val elementSerializer: KSerializer<T>,
) {
    private val listSerializer = ListSerializer(elementSerializer)
    private val dataFile = File(cacheDir, "$name.json")
    // line 1: city slug the body was fetched for; line 2: its Last-Modified.
    private val metaFile = File(cacheDir, "$name-meta.txt")

    companion object {
        private const val TAG = "JsonListCache"

        /** The app's cache: [name] under the app's evictable cache directory. */
        fun <T> inAppCache(context: Context, name: String, elementSerializer: KSerializer<T>): JsonListCache<T> =
            JsonListCache(context.cacheDir, name, elementSerializer)
    }

    fun load(): List<T>? = try {
        if (dataFile.exists()) dataFile.inputStream().buffered().use { LenientJson.decodeFromStream(listSerializer, it) } else null
    } catch (error: Exception) {
        Log.w(TAG, "unreadable cache ${dataFile.name}, fetching anew", error)
        null
    }

    /**
     * Persist the freshly-fetched [list] for [city] together with its
     * [lastModified] header, so a later same-city reload can revalidate.
     */
    fun save(city: String, list: List<T>, lastModified: String?) {
        try {
            dataFile.outputStream().buffered().use { LenientJson.encodeToStream(listSerializer, list, it) }
            metaFile.writeText(city + "\n" + (lastModified ?: ""))
        } catch (error: Exception) {
            // Best-effort; a failed write just means a slower next start.
            Log.e(TAG, "failed to write cache ${dataFile.name}", error)
        }
    }

    /**
     * The `Last-Modified` to replay as `If-Modified-Since`, but only when the
     * cached body belongs to [city]; null for any other city (forcing a full
     * fetch on a city switch — see the class note on the global timestamp).
     */
    fun lastModifiedFor(city: String): String? {
        val (cachedCity, lastModified) = readMeta() ?: return null
        return if (cachedCity == city) lastModified else null
    }

    private fun readMeta(): Pair<String, String?>? = try {
        if (!metaFile.exists()) null
        else metaFile.readText().split("\n", limit = 2).let { lines ->
            val city = lines.getOrNull(0)?.trim().orEmpty()
            if (city.isEmpty()) null
            else city to lines.getOrNull(1)?.trim()?.ifEmpty { null }
        }
    } catch (error: Exception) {
        Log.w(TAG, "unreadable cache metadata ${metaFile.name}, fetching anew", error)
        null
    }
}
