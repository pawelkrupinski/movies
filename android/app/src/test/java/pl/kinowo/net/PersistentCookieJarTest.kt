package pl.kinowo.net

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
