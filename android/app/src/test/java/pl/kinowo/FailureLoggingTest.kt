package pl.kinowo

import android.content.Context
import android.content.ContextWrapper
import android.content.Intent
import android.content.res.AssetManager
import android.content.res.Resources
import android.util.Log
import androidx.datastore.preferences.core.edit
import androidx.datastore.preferences.core.stringPreferencesKey
import kotlinx.coroutines.runBlocking
import kotlinx.serialization.builtins.serializer
import okhttp3.OkHttpClient
import org.junit.Assert.assertEquals
import org.junit.Assert.assertNull
import org.junit.Assert.assertTrue
import org.junit.Before
import org.junit.Rule
import org.junit.Test
import org.junit.rules.TemporaryFolder
import org.junit.runner.RunWith
import org.robolectric.RobolectricTestRunner
import org.robolectric.RuntimeEnvironment
import org.robolectric.annotation.Config
import org.robolectric.shadows.ShadowLog
import pl.kinowo.data.CatalogCache
import pl.kinowo.data.CatalogRepository
import pl.kinowo.data.ClientSupportGate
import pl.kinowo.data.FreshUserPreferences
import pl.kinowo.data.HiddenFilmsOp
import pl.kinowo.data.dataStore
import pl.kinowo.data.JsonListCache
import pl.kinowo.model.Country
import pl.kinowo.net.CatalogApi
import pl.kinowo.net.ClientSupportApi
import pl.kinowo.net.KinowoApi
import pl.kinowo.net.PersistentCookieJar
import pl.kinowo.ui.common.openUrl
import java.io.File

/**
 * A failure the app carries on past is still said, at the level it deserves: ERROR for content it did not expect
 * and a write it lost, WARN where a fallback is the policy.
 */
@RunWith(RobolectricTestRunner::class)
@Config(sdk = [34])
class FailureLoggingTest {

    @get:Rule
    val folder = TemporaryFolder()

    @get:Rule
    val fresh = FreshUserPreferences()

    private val context: Context get() = RuntimeEnvironment.getApplication()

    @Before
    fun clearLog() = ShadowLog.clear()

    private fun logged(tag: String): List<Int> = ShadowLog.getLogsForTag(tag).map { it.type }

    @Test
    fun anUndecodableServerAnswerIsAnError() = runBlocking {
        val catalog = CatalogRepository(
            object : CatalogApi {
                override suspend fun fetchCatalog(ifNoneMatch: String?) =
                    KinowoApi.FetchedCatalog("<html>", "etag", notModified = false)
            },
            CatalogCache(folder.newFolder()),
            seedJson = null,
        )
        catalog.reload()
        assertEquals(listOf(Log.ERROR), logged("CatalogRepository"))

        val gate = ClientSupportGate(
            object : ClientSupportApi {
                override suspend fun fetchClientSupport(): String = "<html>"
            },
            appVersion = "1.0",
        )
        gate.check()
        assertEquals(listOf(Log.ERROR), logged("ClientSupportGate"))
    }

    @Test
    fun anUndecodableStoredCatalogIsAnError() {
        CatalogRepository(api = { error("not fetched") }, CatalogCache(folder.newFolder()), seedJson = "<html>")
        assertEquals(listOf(Log.ERROR), logged("CatalogRepository"))
    }

    /** The ERROR a catalog from our own server raises for a zone this build cannot read: the times it shows
     *  then run on a fallback zone, so someone has to fix the catalog (or update the zone data). */
    @Test
    fun anUnknownTimezoneIsAnErrorNamingItOnce() = runBlocking {
        fun body(zone: String) = """{"countries":[{"code":"us","name":"US","baseUrl":"https://x","language":"en",
            "timezone":"$zone"}],"cities":[
            {"slug":"a","name":"A","lat":1.0,"lon":2.0,"country":"us","timezone":"Moon/Base"},
            {"slug":"b","name":"B","lat":1.0,"lon":2.0,"country":"us","timezone":"Moon/Base"}]}"""
        fun messages() = ShadowLog.getLogsForTag("CatalogRepository").map { it.type to it.msg }

        val repository = CatalogRepository(
            object : CatalogApi {
                override suspend fun fetchCatalog(ifNoneMatch: String?) =
                    KinowoApi.FetchedCatalog(body("Mars/Olympus"), "etag", notModified = false)
            },
            CatalogCache(folder.newFolder()),
            seedJson = """{"etag":"seed","catalog":${body("Europe/London")}}""",
        )
        assertEquals(listOf(Log.ERROR to "unknown timezone ids in the catalog: Moon/Base"), messages())

        ShadowLog.clear()
        repository.reload()
        assertEquals(listOf(Log.ERROR to "unknown timezone ids in the catalog: Mars/Olympus, Moon/Base"), messages())
    }

    /** Stored hidden-film edits that no longer decode are lost, never sent: an ERROR someone must act on. */
    @Test
    fun undecodablePendingHiddenFilmsEditsAreAnError() {
        fresh.write { fresh.context.dataStore.edit { it[stringPreferencesKey("pendingHiddenFilmsOps_pl")] = "<html>" } }
        ShadowLog.clear()
        assertEquals(emptyList<HiddenFilmsOp>(), runBlocking { fresh.prefs.pendingHiddenFilmsOps("pl") })
        assertEquals(listOf(Log.ERROR), logged("UserPreferences"))
    }

    @Test
    fun aCatalogCacheFailureIsSaid() {
        val missing = CatalogCache(File(folder.root, "no/such/dir"))
        missing.save("{}", "etag")
        assertEquals(listOf(Log.ERROR), logged("CatalogCache"))

        ShadowLog.clear()
        val dir = folder.newFolder()
        File(dir, "catalog-body.json").mkdir()
        File(dir, "catalog-etag.txt").writeText("etag")
        assertNull(CatalogCache(dir).load())
        assertEquals(listOf(Log.WARN), logged("CatalogCache"))

        ShadowLog.clear()
        val noAssets = object : ContextWrapper(context) {
            override fun getAssets(): AssetManager = Resources.getSystem().assets
        }
        assertNull(CatalogCache.bundledSeed(noAssets))
        assertEquals(listOf(Log.ERROR), logged("CatalogCache"))
    }

    @Test
    fun aListCacheFailureIsSaid() {
        JsonListCache(File(folder.root, "no/such/dir"), "x", String.serializer()).save("poznan", listOf("a"), null)
        assertEquals(listOf(Log.ERROR), logged("JsonListCache"))

        ShadowLog.clear()
        val dir = folder.newFolder()
        File(dir, "x.json").writeText("<html>")
        File(dir, "x-meta.txt").mkdir()
        val cache = JsonListCache(dir, "x", String.serializer())
        assertNull(cache.load())
        assertNull(cache.lastModifiedFor("poznan"))
        assertEquals(listOf(Log.WARN, Log.WARN), logged("JsonListCache"))
    }

    @Test
    fun undecodableStoredCookiesAreAnError() {
        context.getSharedPreferences("kinowo_cookies", Context.MODE_PRIVATE).edit().putString("cookies", "secret").commit()
        PersistentCookieJar(context)
        assertEquals(listOf(Log.ERROR), logged("PersistentCookieJar"))
        assertTrue(ShadowLog.getLogs().none { "secret" in it.msg })
    }

    @Test
    fun aLinkThatFailsToOpenIsAWarning() {
        val refusing = object : ContextWrapper(context) {
            override fun startActivity(intent: Intent) = throw SecurityException("refused")
        }
        openUrl(refusing, "https://kinowo.net")
        assertEquals(listOf(Log.WARN), logged("PosterImage"))
    }

    @Test
    fun anUnreadableInstalledVersionIsAnError() {
        val unknownPackage = object : ContextWrapper(context) {
            override fun getPackageName() = "no.such.package"
        }
        kinowoViewModelFactory(
            unknownPackage, Country.default, OkHttpClient(), PersistentCookieJar(context), SystemClocks.wall,
        ) { 0L }
        assertEquals(listOf(Log.ERROR), logged("KinowoGraph"))
    }
}
