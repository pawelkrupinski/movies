package pl.kinowo.auth

import pl.kinowo.net.HttpExchange
import pl.kinowo.net.HttpOutcome
import pl.kinowo.net.JSON_MEDIA_TYPE
import kotlinx.coroutines.Dispatchers
import kotlinx.coroutines.withContext
import kotlinx.serialization.Serializable
import kotlinx.serialization.decodeFromString
import kotlinx.serialization.encodeToString
import okhttp3.OkHttpClient
import okhttp3.Request
import okhttp3.RequestBody.Companion.toRequestBody
import java.io.IOException
import pl.kinowo.net.LenientJson

/**
 * The account's language pick — the one thing still riding the legacy
 * `/api/me/state` document now that hiddenFilms moved to [HiddenFilmsClient]
 * and disabledCinemas is device-local: there's no granular endpoint for a
 * single scalar pick, only for the two sets that used to share this document
 * with it. Mirrors iOS's
 * equivalent split.
 */
interface LanguageClient {
    /** The account's current pick, or null if it hasn't made one. */
    suspend fun fetch(): String?

    /** Push this device's explicit pick as the account's. Throws when the
     *  server did not accept it: [LanguagePushRefused] when it never will (the
     *  caller then stops owing the pick), anything else when a retry may land. */
    suspend fun push(language: String)
}

/** The server refused a pushed pick for good — a 400, which is what
 *  `UserStateController.put` answers for a language it does not know, and no
 *  amount of resending changes. Every other failure is retried: a 403 in
 *  particular is as likely a Cloudflare challenge in front of the app as
 *  anything the app said. Same rule as iOS `LanguagePushRefused` and the web's
 *  `_languagePickRefused`. */
class LanguagePushRefused(val statusCode: Int) : IOException("HTTP $statusCode") {
    companion object {
        val PERMANENT_STATUSES = setOf(400)

        fun isPermanent(statusCode: Int): Boolean = statusCode in PERMANENT_STATUSES
    }
}

class HttpLanguageClient(
    internal val baseUrl: String,
    private val client: OkHttpClient,
    /** See [pl.kinowo.net.appUserAgent]. */
    private val userAgent: String,
) : LanguageClient {


    override suspend fun fetch(): String? = withContext(Dispatchers.IO) {
        val request = Request.Builder()
            .url("$baseUrl/api/me/state")
            .header("User-Agent", userAgent)
            .build()
        client.newCall(request).execute().use { response ->
            if (!response.isSuccessful) throw IOException("HTTP ${response.code}")
            LenientJson.decodeFromString<WireLanguage>(response.body.string()).language
        }
    }

    // PUT /api/me/state writes only `language` (the server ignores any other
    // key). `language`'s default (null) plus [LenientJson]'s
    // default `encodeDefaults = false` OMITS the key entirely rather than
    // sending an explicit `null` when there's nothing to push — this method
    // is never actually called with one, but the wire shape stays correct
    // either way: an absent key means "leave the stored pick alone", an
    // explicit `null` means "clear it", and only the server-side caller of
    // THIS endpoint ever wants the latter.
    override suspend fun push(language: String) = withContext(Dispatchers.IO) {
        val payload = LenientJson.encodeToString(WireLanguage(language))
        val request = Request.Builder()
            .url("$baseUrl/api/me/state")
            .header("User-Agent", userAgent)
            .put(payload.toRequestBody(JSON_MEDIA_TYPE))
            .build()
        client.newCall(request).execute().use { response ->
            when (HttpExchange.outcomeOf(response.code, LanguagePushRefused.PERMANENT_STATUSES)) {
                HttpOutcome.Ok -> Unit
                HttpOutcome.Refused -> throw LanguagePushRefused(response.code)
                else -> throw IOException("HTTP ${response.code}")
            }
        }
    }

    @Serializable
    private data class WireLanguage(val language: String? = null)
}
