package pl.kinowo.net

import android.content.Context
import android.util.Log
import kotlinx.serialization.Serializable
import kotlinx.serialization.encodeToString
import okhttp3.Cookie
import okhttp3.CookieJar
import okhttp3.HttpUrl
import java.util.concurrent.atomic.AtomicReference

/**
 * A disk-backed [CookieJar] so the signed-in session cookie survives app
 * restarts. iOS gets this for free from `URLSession.shared` +
 * `HTTPCookieStorage.shared`; OkHttp ships no cookie store at all, so we
 * persist one to SharedPreferences and reload it on construction.
 *
 * The whole cookie set is small (a single Play session cookie in practice),
 * so each write re-serialises the lot — no need for anything cleverer.
 * Expired cookies are dropped on load and on every save.
 */
class PersistentCookieJar(context: Context) : CookieJar {

    private val store = context.getSharedPreferences("kinowo_cookies", Context.MODE_PRIVATE)

    // Keyed by identity (name + domain + path) so a refreshed cookie replaces
    // the old one rather than accumulating duplicates. An immutable map swapped
    // atomically: every change is one updateAndGet, so no lock and no lost update.
    private val cookies = AtomicReference<Map<String, Cookie>>(emptyMap())

    init {
        store.getString(KEY, null)?.let { raw ->
            cookies.set(
                runCatching { LenientJson.decodeFromString<List<Record>>(raw) }
                    // The class alone is logged: the message would quote the stored cookies.
                    .onFailure { Log.e("PersistentCookieJar", "undecodable stored cookies: ${it.javaClass.simpleName}") }
                    .getOrDefault(emptyList())
                    .map { it.toCookie() }
                    .filter { it.expiresAt > now() }
                    .associateBy { keyOf(it) },
            )
        }
    }

    override fun saveFromResponse(url: HttpUrl, responseCookies: List<Cookie>) {
        val at = now()
        cookies.updateAndGet { held ->
            val next = LinkedHashMap(held)
            for (cookie in responseCookies) {
                val k = keyOf(cookie)
                if (cookie.expiresAt <= at) next.remove(k) else next[k] = cookie
            }
            next
        }
        persist()
    }

    override fun loadForRequest(url: HttpUrl): List<Cookie> {
        val at = now()
        val before = cookies.get()
        val live = before.filterValues { it.expiresAt > at }
        // Only the caller that swapped the pruned set in writes it.
        if (live.size != before.size && cookies.compareAndSet(before, live)) persist()
        return live.values.filter { it.matches(url) }
    }

    /** Wipe every stored cookie — used on sign-out / account deletion. */
    fun clear() {
        cookies.set(emptyMap())
        persist()
    }

    // Writes until the set it wrote is still the held one: a save landing between
    // this caller's read and its write may already be on disk, and this older set
    // has just replaced it there.
    private fun persist() {
        do {
            val written = cookies.get()
            val raw = LenientJson.encodeToString(written.values.map(::record))
            store.edit().putString(KEY, raw).apply()
        } while (cookies.get() !== written)
    }

    private fun now() = System.currentTimeMillis()

    private fun keyOf(c: Cookie) = "${c.name}\u0000${c.domain}\u0000${c.path}"

    @Serializable
    private data class Record(
        val name: String,
        val value: String,
        val domain: String,
        val path: String,
        val expiresAt: Long,
        val secure: Boolean,
        val httpOnly: Boolean,
        val hostOnly: Boolean,
    )

    // The stored shape's two mappings, apart from it: [Record] is the wire data alone.
    private fun Record.toCookie(): Cookie {
        val b = Cookie.Builder().name(name).value(value).path(path).expiresAt(expiresAt)
        if (hostOnly) b.hostOnlyDomain(domain) else b.domain(domain)
        if (secure) b.secure()
        if (httpOnly) b.httpOnly()
        return b.build()
    }

    private fun record(c: Cookie) = Record(
        name = c.name, value = c.value, domain = c.domain, path = c.path,
        expiresAt = c.expiresAt, secure = c.secure, httpOnly = c.httpOnly,
        hostOnly = c.hostOnly,
    )

    private companion object {
        const val KEY = "cookies"
    }
}
