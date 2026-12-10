package pl.kinowo.net

import android.content.ContextWrapper
import android.content.SharedPreferences
import androidx.test.core.app.ApplicationProvider
import okhttp3.Cookie
import okhttp3.HttpUrl.Companion.toHttpUrl
import org.junit.Assert.assertEquals
import org.junit.Assert.assertTrue
import org.junit.Test
import org.junit.runner.RunWith
import org.robolectric.RobolectricTestRunner
import org.robolectric.annotation.Config
import java.util.concurrent.CyclicBarrier
import java.util.concurrent.Executors
import java.util.concurrent.TimeUnit
import java.util.concurrent.atomic.AtomicBoolean

/** The cookie jar keeps every concurrent save, drops expired cookies, and survives a restart. */
@RunWith(RobolectricTestRunner::class)
@Config(sdk = [34])
class PersistentCookieJarTest {

    private val url = "https://kinowo.net/".toHttpUrl()
    private fun jar() = PersistentCookieJar(ApplicationProvider.getApplicationContext())
    private fun cookie(name: String, expiresAt: Long = System.currentTimeMillis() + 3_600_000) =
        Cookie.Builder().name(name).value("v").domain("kinowo.net").path("/").expiresAt(expiresAt).build()

    @Test
    fun saves_from_racing_threads_are_all_kept_and_persisted() {
        val jar = jar().also { it.clear() }
        val threads = 8
        val barrier = CyclicBarrier(threads)
        val pool = Executors.newFixedThreadPool(threads)
        val futures = (0 until threads).map { i ->
            pool.submit {
                barrier.await()
                jar.saveFromResponse(url, listOf(cookie("c$i")))
            }
        }
        futures.forEach { it.get(10, TimeUnit.SECONDS) }
        pool.shutdown()

        assertEquals((0 until threads).map { "c$it" }.toSet(), jar.loadForRequest(url).map { it.name }.toSet())
        assertEquals(threads, jar().loadForRequest(url).size) // reloaded from disk
    }

    /** The race above, made certain: a second save lands between the first one's snapshot and its write. */
    @Test
    fun a_save_landing_while_an_older_one_is_written_is_still_on_disk() {
        jar().clear()
        lateinit var jar: PersistentCookieJar
        jar = PersistentCookieJar(BeforeFirstEdit { jar.saveFromResponse(url, listOf(cookie("newer"))) })

        jar.saveFromResponse(url, listOf(cookie("older")))

        assertEquals(setOf("older", "newer"), jar().loadForRequest(url).map { it.name }.toSet())
    }

    /** A context whose preferences run [interleaved] once, when the first write is about to start. */
    private class BeforeFirstEdit(private val interleaved: () -> Unit) :
        ContextWrapper(ApplicationProvider.getApplicationContext()) {
        private val pending = AtomicBoolean(true)

        override fun getSharedPreferences(name: String, mode: Int): SharedPreferences {
            val real = super.getSharedPreferences(name, mode)
            return object : SharedPreferences by real {
                override fun edit(): SharedPreferences.Editor {
                    if (pending.compareAndSet(true, false)) interleaved()
                    return real.edit()
                }
            }
        }
    }

    @Test
    fun an_expired_cookie_is_dropped_and_clear_wipes_the_rest() {
        val jar = jar().also { it.clear() }
        jar.saveFromResponse(url, listOf(cookie("keep"), cookie("old", expiresAt = 1L)))
        assertEquals(listOf("keep"), jar.loadForRequest(url).map { it.name })
        jar.clear()
        assertTrue(jar.loadForRequest(url).isEmpty())
        assertTrue(jar().loadForRequest(url).isEmpty())
    }
}
