package pl.kinowo

import kotlinx.coroutines.flow.MutableStateFlow
import kotlinx.coroutines.test.UnconfinedTestDispatcher
import kotlinx.coroutines.test.advanceUntilIdle
import kotlinx.coroutines.test.runTest
import org.junit.Assert.assertEquals
import org.junit.Assert.assertTrue
import org.junit.Test
import pl.kinowo.auth.StateSyncService
import pl.kinowo.auth.UserProfile
import pl.kinowo.data.HiddenFilmsOp
import kotlinx.coroutines.ExperimentalCoroutinesApi

/** Sign-in merge, per-country migration and the server-authoritative guarantee (mirrors iOS `StateSyncServiceTests`). */
@OptIn(ExperimentalCoroutinesApi::class)
class StateSyncServiceLoginTest : StateSyncServiceTestBase() {

    @Test
    fun loginSyncsRemoteHiddenIntoEmptyLocal() = runTest(UnconfinedTestDispatcher()) {
        prefs.countryState.value = "pl"
        client.remote["pl"] = setOf("Film A", "Film B")
        startService()
        login()
        advanceUntilIdle()

        assertEquals(setOf("Film A", "Film B"), prefs.hiddenState)
    }

    @Test
    fun loginMergesLocalAndRemoteHiddenPushingOnlyTheLocalOnlyTitles() = runTest(UnconfinedTestDispatcher()) {
        prefs.countryState.value = "pl"
        prefs.hiddenByCountry["pl"] = setOf("Local Only")
        client.remote["pl"] = setOf("Remote Only")
        startService()
        login()
        advanceUntilIdle()

        assertEquals(setOf("Local Only", "Remote Only"), prefs.hiddenState)
        // Only the title the server didn't already have was pushed — there is
        // no bulk write, so the diff must be exact, not "everything local".
        assertEquals(listOf("Local Only" to "pl"), client.hideCalls)
    }

    @Test
    fun noSyncWhenNotLoggedIn() = runTest(UnconfinedTestDispatcher()) {
        prefs.countryState.value = "pl"
        client.remote["pl"] = setOf("Film A")
        startService()
        advanceUntilIdle()

        assertTrue(prefs.hiddenState.isEmpty())
        assertTrue(client.hideCalls.isEmpty())
    }

    @Test
    fun noCountryPickedYetSyncsTheDefaultCountryTheAppIsBrowsing() = runTest(UnconfinedTestDispatcher()) {
        // countryState left null — a manual city pick at the gate, or an
        // install that predates the country picker. The app is still browsing
        // Poland (Country.byCode(null)), so its hides must still sync as "pl".
        client.remote["pl"] = setOf("Film A")
        startService()
        login()
        advanceUntilIdle()

        assertEquals(setOf("Film A"), prefs.hiddenState)
        assertEquals(listOf("pl"), client.fetchCalls)
    }

    @Test
    fun aLegacyUppercaseCountryCodeSyncsUnderItsCurrentServerCode() = runTest(UnconfinedTestDispatcher()) {
        // Earlier builds persisted ISO codes; the per-country API and the
        // migration-flag keys use the server's code space.
        prefs.countryState.value = "GB"
        prefs.hiddenByCountry["uk"] = setOf("Local Only")
        startService()
        login()
        advanceUntilIdle()

        assertEquals(listOf("Local Only" to "uk"), client.hideCalls)
    }

    @Test
    fun aHidePushedWithNoCountryPickedGoesToTheDefaultCountry() = runTest(UnconfinedTestDispatcher()) {
        val service = startService()
        login()
        advanceUntilIdle()

        service.hide("pl", "Film A")
        advanceUntilIdle()

        assertEquals(listOf("Film A" to "pl"), client.hideCalls)
    }

    @Test
    fun fetchFailurePreservesLocalState() = runTest(UnconfinedTestDispatcher()) {
        prefs.countryState.value = "pl"
        prefs.hiddenByCountry["pl"] = setOf("My Film")
        client.shouldFailFetch = true
        startService()
        login()
        advanceUntilIdle()

        assertEquals(setOf("My Film"), prefs.hiddenState)
        assertTrue(client.hideCalls.isEmpty())
    }

    /** Regression: once migration has run for a country, a later reconcile
     *  MIRRORS the server for THAT country, not union. A film removed on
     *  another device (server now empty) must not be resurrected from this
     *  device's stale local copy. */
    @Test
    fun serverAuthoritativeAfterFirstSyncDropsStaleLocal() = runTest(UnconfinedTestDispatcher()) {
        prefs.countryState.value = "pl"
        client.remote["pl"] = setOf("Film A")
        startService()
        login()
        advanceUntilIdle()
        assertEquals(setOf("Film A"), prefs.hiddenState)
        assertTrue(prefs.isHiddenFilmsMigrated("pl"))

        // Another device removes Film A from the account.
        client.remote["pl"] = emptySet()

        val userFlow2 = MutableStateFlow<UserProfile?>(null)
        StateSyncService(prefs, userFlow2, client, languageClient, backgroundScope).also { it.start() }
        userFlow2.value = UserProfile(displayName = "Test", email = "test@test.com", provider = "google")
        advanceUntilIdle()

        assertEquals(emptySet<String>(), prefs.hiddenState)
    }

    /** Each country migrates independently — a country already synced doesn't
     *  make a DIFFERENT, never-reconciled country server-authoritative too. */
    @Test
    fun migrationIsPerCountryNotGlobal() = runTest(UnconfinedTestDispatcher()) {
        prefs.countryState.value = "pl"
        client.remote["pl"] = setOf("Film PL")
        startService()
        login()
        advanceUntilIdle()
        assertTrue(prefs.isHiddenFilmsMigrated("pl"))
        assertTrue(!prefs.isHiddenFilmsMigrated("us"))
    }

    @Test
    fun logoutReArmsMigration() = runTest(UnconfinedTestDispatcher()) {
        prefs.countryState.value = "pl"
        client.remote["pl"] = setOf("Film A")
        startService()
        login()
        advanceUntilIdle()
        assertTrue(prefs.isHiddenFilmsMigrated("pl"))

        userFlow.value = null // logout
        advanceUntilIdle()
        assertTrue(!prefs.isHiddenFilmsMigrated("pl"))
    }

    /** A hide the server refuses for good (a title over its length bound: a
     *  400) can never land: kept queued, it was re-sent on every reconcile and
     *  held back every edit queued behind it, and the reconcile never fetched
     *  again. It is dropped — as the web drops it — the edits behind it land,
     *  and the server's list replaces the title nobody will ever store. */
    @Test
    fun aHideRefusedForGoodIsDroppedAndTheEditsBehindItLand() = runTest(UnconfinedTestDispatcher()) {
        prefs.countryState.value = "pl"
        val service = startService()
        login()
        advanceUntilIdle()

        val overLong = "x".repeat(FakeHiddenFilmsClient.MaxTitleLength + 1)
        prefs.hiddenByCountry["pl"] = setOf(overLong)
        service.hide("pl", overLong)
        prefs.hiddenByCountry["pl"] = setOf(overLong, "Film A")
        service.hide("pl", "Film A")
        advanceUntilIdle()
        assertEquals(setOf("Film A"), client.remote["pl"])
        assertEquals(emptyList<HiddenFilmsOp>(), prefs.pendingHiddenFilmsOps("pl"))

        val refusedSends = client.hideCalls.count { it.first == overLong }
        service.reconcileCurrentCountry()
        assertEquals("the refused hide must not be sent again", refusedSends, client.hideCalls.count { it.first == overLong })
        assertEquals(setOf("Film A"), prefs.hiddenState)
    }

    /** The same refusal met by a first sign-in's union: it must not stop the
     *  country migrating (every later reconcile would redo the union and meet
     *  it again), and the list still ends on the server's. */
    @Test
    fun aHideRefusedForGoodInTheFirstSyncUnionStillMigrates() = runTest(UnconfinedTestDispatcher()) {
        prefs.countryState.value = "pl"
        val overLong = "x".repeat(FakeHiddenFilmsClient.MaxTitleLength + 1)
        prefs.hiddenByCountry["pl"] = setOf(overLong, "Film A")
        val service = startService()
        login()
        advanceUntilIdle()
        assertTrue(prefs.isHiddenFilmsMigrated("pl"))
        assertEquals(setOf("Film A"), client.remote["pl"])

        service.reconcileCurrentCountry()
        assertEquals(setOf("Film A"), prefs.hiddenState)
        assertEquals("the refused hide must not be sent again", 1, client.hideCalls.count { it.first == overLong })
    }
}
