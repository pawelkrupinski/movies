package pl.kinowo

import kotlinx.coroutines.CompletableDeferred
import kotlinx.coroutines.awaitCancellation
import kotlinx.coroutines.flow.MutableStateFlow
import kotlinx.coroutines.launch
import kotlinx.coroutines.test.UnconfinedTestDispatcher
import kotlinx.coroutines.test.advanceTimeBy
import kotlinx.coroutines.test.advanceUntilIdle
import kotlinx.coroutines.test.runCurrent
import kotlinx.coroutines.test.runTest
import kotlinx.coroutines.yield
import org.junit.Assert.assertEquals
import org.junit.Assert.assertFalse
import org.junit.Assert.assertNull
import org.junit.Assert.assertTrue
import org.junit.Test
import pl.kinowo.auth.StateSyncService
import pl.kinowo.auth.UserProfile
import pl.kinowo.data.HiddenFilmsOp
import kotlinx.coroutines.ExperimentalCoroutinesApi

/** The hidden-films edit queue: immediate pushes, retries, reconcile, and logout / country-switch races. */
@OptIn(ExperimentalCoroutinesApi::class)
class StateSyncServiceEditQueueTest : StateSyncServiceTestBase() {

    @Test
    fun hideFiresImmediatelyWithNoDebounce() = runTest(UnconfinedTestDispatcher()) {
        prefs.countryState.value = "pl"
        val service = startService()
        login()
        advanceUntilIdle() // merge completes

        service.hide("pl", "New Hide")
        runCurrent() // no advanceTimeBy — proves there's no debounce left to wait out

        assertTrue(client.hideCalls.contains("New Hide" to "pl"))
    }

    @Test
    fun unhideFiresImmediately() = runTest(UnconfinedTestDispatcher()) {
        prefs.countryState.value = "pl"
        val service = startService()
        login()
        advanceUntilIdle()

        service.unhide("pl", "Gone")
        runCurrent()

        assertEquals(listOf("Gone" to "pl"), client.unhideCalls)
    }

    @Test
    fun clearFiresImmediately() = runTest(UnconfinedTestDispatcher()) {
        prefs.countryState.value = "pl"
        val service = startService()
        login()
        advanceUntilIdle()

        service.clear("pl")
        runCurrent()

        assertEquals(listOf("pl"), client.clearCalls)
    }

    /** A hide whose push failed used to be left to a "later reconcile" that
     *  never re-sent it: the conditional fetch answered 304 (or a 200 without
     *  the title, dropping it locally). The failed write is queued and the
     *  next reconcile sends it before it fetches. Mirrors iOS. */
    @Test
    fun aFailedHidePushIsResentOnTheNextReconcile() = runTest(UnconfinedTestDispatcher()) {
        prefs.countryState.value = "pl"
        val service = startService()
        login()
        advanceUntilIdle()

        client.shouldFailWrite = true
        prefs.hiddenByCountry["pl"] = setOf("Offline Hide") // the ViewModel's local write
        service.hide("pl", "Offline Hide")
        advanceUntilIdle()

        client.shouldFailWrite = false
        service.reconcileCurrentCountry()
        advanceUntilIdle()

        assertEquals(listOf("Offline Hide" to "pl", "Offline Hide" to "pl"), client.hideCalls)
        assertEquals(setOf("Offline Hide"), client.remote["pl"])
        assertEquals(setOf("Offline Hide"), prefs.hiddenState)
        assertEquals(emptyList<HiddenFilmsOp>(), prefs.pendingHiddenFilmsOps("pl"))
    }

    /** Failed unhide: the reconcile must not resurrect the title from the
     *  server's stale set before the unhide reaches it. */
    @Test
    fun aFailedUnhidePushIsResentBeforeTheReconcileFetches() = runTest(UnconfinedTestDispatcher()) {
        prefs.countryState.value = "pl"
        client.remote["pl"] = setOf("Was Hidden")
        val service = startService()
        login()
        advanceUntilIdle()

        client.shouldFailWrite = true
        prefs.hiddenByCountry["pl"] = emptySet()
        service.unhide("pl", "Was Hidden")
        advanceUntilIdle()

        client.shouldFailWrite = false
        service.reconcileCurrentCountry()
        advanceUntilIdle()

        assertEquals(2, client.unhideCalls.size)
        assertEquals(emptySet<String>(), prefs.hiddenState)
    }

    /** A write's response is the server's WHOLE set. Its validators vouch for
     *  that set only — when it differs from the local bucket (another device
     *  changed it), storing them would make the next fetch a 304 that hides
     *  the difference forever. They are dropped instead. */
    @Test
    fun aPushResponseThatDiffersFromLocalDropsTheValidators() = runTest(UnconfinedTestDispatcher()) {
        prefs.countryState.value = "pl"
        client.remote["pl"] = setOf("A")
        val service = startService()
        login()
        advanceUntilIdle()

        client.remote["pl"] = setOf("A", "From Elsewhere")
        prefs.hiddenByCountry["pl"] = setOf("A", "New")
        service.hide("pl", "New")
        advanceUntilIdle()

        assertNull(prefs.hiddenFilmsEtag("pl"))
    }

    @Test
    fun writesNeverFireWhenLoggedOut() = runTest(UnconfinedTestDispatcher()) {
        prefs.countryState.value = "pl"
        val service = startService()
        // never logged in
        service.hide("pl", "Nope")
        runCurrent()

        assertTrue(client.hideCalls.isEmpty())
    }

    @Test
    fun reconcileCurrentCountryPicksUpARemoteChangeOnForegroundResume() = runTest(UnconfinedTestDispatcher()) {
        prefs.countryState.value = "pl"
        client.remote["pl"] = setOf("Film A")
        val service = startService()
        login()
        advanceUntilIdle()
        assertEquals(setOf("Film A"), prefs.hiddenState)

        client.remote["pl"] = setOf("Film A", "Film B") // changed elsewhere while backgrounded
        service.reconcileCurrentCountry()
        advanceUntilIdle()

        assertEquals(setOf("Film A", "Film B"), prefs.hiddenState)
    }

    /** Most users never sign in, and every one of their foregrounds calls
     *  this: it must not spend a request the server can only answer 401. */
    @Test
    fun aForegroundResumeWhileSignedOutSendsNothing() = runTest(UnconfinedTestDispatcher()) {
        prefs.countryState.value = "pl"
        val service = startService()

        service.reconcileCurrentCountry()
        advanceUntilIdle()

        assertEquals(emptyList<String>(), client.fetchCalls)
    }

    /** The first sign-in's hides of local-only titles go through the edit
     *  queue: an unhide the user makes while one is on the wire is sent after
     *  it, not beside it — otherwise it could land first and the server would
     *  keep a title the device no longer hides, with validators vouching for it. */
    @Test
    fun anUnhideDuringTheFirstSignInMigrationLandsAfterTheMigrationsHide() = runTest(UnconfinedTestDispatcher()) {
        prefs.countryState.value = "pl"
        prefs.hiddenByCountry["pl"] = setOf("A", "B")
        val held = CompletableDeferred<Unit>()
        client.beforeWriteApplied = { title -> if (title == "A") held.await() }
        val service = startService()
        login()
        runCurrent() // the migration's hide of A is on the wire

        client.beforeWriteApplied = {}
        prefs.hiddenByCountry["pl"] = setOf("B")
        service.unhide("pl", "A")
        runCurrent()
        held.complete(Unit)
        advanceUntilIdle()

        assertEquals(setOf("B"), client.remote["pl"])
        assertEquals(setOf("B"), prefs.hiddenState)
    }

    /** An edit is queued for the country it was made in, even when the
     *  country changes before its turn at the queue comes. */
    @Test
    fun anEditIsQueuedForTheCountryItWasMadeInEvenWhenTheCountryChangesFirst() = runTest(UnconfinedTestDispatcher()) {
        prefs.countryState.value = "pl"
        val service = startService()
        login()
        advanceUntilIdle()

        val held = CompletableDeferred<Unit>()
        prefs.beforeSetPendingOps = { held.await() }
        service.hide("pl", "First") // parks mid-enqueue, holding the queue
        prefs.beforeSetPendingOps = {}
        service.hide("pl", "Second") // waits its turn
        prefs.countryState.value = "uk"
        held.complete(Unit)
        advanceUntilIdle()

        assertEquals(listOf("First" to "pl", "Second" to "pl"), client.hideCalls)
    }

    /** An edit made while a logout is still clearing the sync state is not
     *  queued: queued, it would reach whichever account signs in next — a
     *  clear would wipe that account's list. */
    @Test
    fun anEditMadeDuringALogoutIsNotSentToTheNextAccount() = runTest(UnconfinedTestDispatcher()) {
        prefs.countryState.value = "pl"
        val service = startService()
        login()
        advanceUntilIdle()

        val held = CompletableDeferred<Unit>()
        prefs.beforeSetPendingLanguage = { held.await() }
        client.signedIn = false
        userFlow.value = null // the logout parks mid-clear
        service.clear("pl")
        runCurrent()
        prefs.beforeSetPendingLanguage = {}
        held.complete(Unit)
        advanceUntilIdle()

        client.signedIn = true
        client.remote["pl"] = setOf("Theirs")
        login() // another account, on this device
        advanceUntilIdle()

        assertEquals(setOf("Theirs"), client.remote["pl"])
    }

    // ── Country switches — hiddenFilms is per country on both sides ────────

    /** A switch re-runs the first-login union for a never-synced country.
     *  With one device-wide set, that union pulled the OLD country's hides in
     *  and uploaded them to the new country's account row. */
    @Test
    fun switchingToANeverSyncedCountryNeverUploadsTheOldCountrysHides() = runTest(UnconfinedTestDispatcher()) {
        prefs.countryState.value = "pl"
        client.remote["pl"] = setOf("Film PL")
        startService()
        login()
        advanceUntilIdle()

        // MainActivity recreates on a country switch: a fresh service, same prefs.
        prefs.countryState.value = "uk"
        client.remote["uk"] = setOf("Film UK")
        val userAfterSwitch = MutableStateFlow<UserProfile?>(null)
        StateSyncService(prefs, userAfterSwitch, client, languageClient, backgroundScope).also { it.start() }
        userAfterSwitch.value = UserProfile(displayName = "Test", email = "test@test.com", provider = "google")
        advanceUntilIdle()

        assertTrue("nothing from Poland may be pushed to the UK row", client.hideCalls.none { it.second == "uk" })
        assertEquals(setOf("Film UK"), prefs.hiddenState)
        assertEquals(setOf("Film PL"), prefs.hiddenByCountry["pl"])
    }

    /** Switching back to an already-synced country usually answers 304 —
     *  which must leave THAT country's own set showing, not whatever the
     *  other country last put in a shared one. */
    @Test
    fun aNotModifiedOnSwitchBackKeepsThatCountrysOwnSet() = runTest(UnconfinedTestDispatcher()) {
        prefs.countryState.value = "pl"
        client.remote["pl"] = setOf("Film PL")
        startService()
        login()
        advanceUntilIdle()
        prefs.setHiddenFilms("uk", setOf("Film UK"))

        val service = StateSyncService(prefs, userFlow, client, languageClient, backgroundScope)
        service.reconcileCurrentCountry()

        assertEquals(setOf("Film PL"), prefs.hiddenState)
    }

    /** A reconcile still in flight when the country changes writes the result
     *  to the country it FETCHED, never onto the one selected by the time it
     *  lands. */
    @Test
    fun aReconcileLandingAfterASwitchWritesOnlyItsOwnCountry() = runTest(UnconfinedTestDispatcher()) {
        prefs.countryState.value = "pl"
        client.remote["pl"] = setOf("Film PL")
        val gate = kotlinx.coroutines.CompletableDeferred<Unit>()
        client.beforeFetch = { gate.await() }
        startService()
        login()
        runCurrent() // the pl reconcile is now parked inside fetch

        prefs.countryState.value = "uk"
        prefs.setHiddenFilms("uk", setOf("Film UK"))
        gate.complete(Unit)
        advanceUntilIdle()

        assertEquals(setOf("Film UK"), prefs.hiddenState)
        assertEquals(setOf("Film PL"), prefs.hiddenByCountry["pl"])
    }

    /** A hide made while a reconcile's fetch is on the wire is newer than the
     *  set that fetch carries: applying the response would drop it locally
     *  (and store validators for a set this device no longer holds) until the
     *  next resume. The reconcile leaves local alone; the hide's own write
     *  brings the server level. Mirrors iOS. */
    @Test
    fun aHideMadeDuringAReconcileFetchSurvivesItsResponse() = runTest(UnconfinedTestDispatcher()) {
        prefs.countryState.value = "pl"
        val service = startService()
        login()
        advanceUntilIdle()

        client.remote["pl"] = setOf("Elsewhere") // so the fetch answers 200, not 304
        val gate = CompletableDeferred<Unit>()
        client.beforeFetchResponse = { gate.await() }
        launch { service.reconcileCurrentCountry() }
        runCurrent() // the fetch has read the server's set and is parked
        prefs.setHiddenFilms("pl", setOf("Mid Fetch"))
        service.hide("pl", "Mid Fetch")
        runCurrent()
        gate.complete(Unit)
        advanceUntilIdle()

        assertEquals(setOf("Mid Fetch"), prefs.hiddenState)
        client.beforeFetchResponse = {}
        service.reconcileCurrentCountry()
        assertEquals(setOf("Elsewhere", "Mid Fetch"), prefs.hiddenState)
    }

    /** An edit is persisted BEFORE anything is sent, even while an earlier
     *  edit's request is still in flight — or a process death during that
     *  request loses it: local shows it, the server never gets it, and the
     *  next reconcile takes the server's set back. */
    @Test
    fun anEditIsQueuedWhileAnEarlierOneIsStillInFlight() = runTest(UnconfinedTestDispatcher()) {
        prefs.countryState.value = "pl"
        val service = startService()
        login()
        advanceUntilIdle()

        val gate = CompletableDeferred<Unit>()
        client.beforeWriteResponse = { gate.await() }
        service.hide("pl", "First")
        runCurrent() // First is on the wire
        service.hide("pl", "Second")
        runCurrent()

        assertEquals(listOf(HiddenFilmsOp.Hide("First"), HiddenFilmsOp.Hide("Second")), prefs.pendingHiddenFilmsOps("pl"))
        gate.complete(Unit)
        advanceUntilIdle()
        assertEquals(emptyList<HiddenFilmsOp>(), prefs.pendingHiddenFilmsOps("pl"))
        assertEquals(setOf("First", "Second"), client.remote["pl"])
    }

    /** An edit still on the wire at a logout: the logout forgets the queue,
     *  and the next session queues its own edits. When the old response
     *  lands it must not dequeue the NEW session's first edit as if it were
     *  the one just sent — that edit would never reach the server. Mirrors iOS. */
    @Test
    fun aResponseLandingAfterALogoutLeavesTheNextSessionsQueueAlone() = runTest(UnconfinedTestDispatcher()) {
        prefs.countryState.value = "pl"
        val service = startService()
        login()
        advanceUntilIdle()

        val gate = CompletableDeferred<Unit>()
        client.beforeWriteResponse = { gate.await() }
        prefs.setHiddenFilms("pl", setOf("First"))
        service.hide("pl", "First")
        runCurrent() // applied by the server, its response on the wire
        userFlow.value = null
        runCurrent()
        login()
        runCurrent()
        client.beforeWriteResponse = {}
        prefs.setHiddenFilms("pl", emptySet())
        service.clear("pl")
        runCurrent()
        gate.complete(Unit)
        advanceUntilIdle()

        assertEquals(listOf("pl"), client.clearCalls)
        assertEquals(emptySet<String>(), client.remote["pl"])
    }

    /** A foreground reconcile's first-sync fetch still on the wire at a
     *  logout (it is not the login job, so the logout does not cancel it):
     *  when it lands it must neither re-queue this device's hides — the next
     *  sign-in would send them to whichever account that is — nor merge the
     *  signed-out account's set into the device's. Mirrors iOS. */
    @Test
    fun aFirstSyncFetchLandingAfterALogoutQueuesNothingForTheNextAccount() = runTest(UnconfinedTestDispatcher()) {
        prefs.countryState.value = "pl"
        prefs.setHiddenFilms("pl", setOf("Mine"))
        client.remote["pl"] = setOf("Theirs")
        val gate = CompletableDeferred<Unit>()
        client.beforeFetchResponse = { gate.await() }
        val service = startService()
        login()
        runCurrent() // the login job's fetch is parked
        launch { service.reconcileCurrentCountry() } // a foreground resume's, parked too
        runCurrent()
        userFlow.value = null
        runCurrent()
        gate.complete(Unit)
        advanceUntilIdle()

        assertEquals(emptyList<HiddenFilmsOp>(), prefs.pendingHiddenFilmsOps("pl"))
        assertEquals(setOf("Mine"), prefs.hiddenState)
    }

    /** A logout landing while a first sync is still writing its result (a
     *  slow DataStore edit, after the fetch was checked) must not leave the
     *  country marked synced: the logout cleared that flag for the next
     *  account, whose first sign-in owes the union of this device's hides —
     *  marked synced, its server set would replace them instead. */
    @Test
    fun aLogoutDuringAFirstSyncsWritesLeavesTheCountryUnsynced() = runTest(UnconfinedTestDispatcher()) {
        prefs.countryState.value = "pl"
        client.remote["pl"] = setOf("Theirs")
        // The login job's own fetch never answers; a foreground reconcile's does.
        client.beforeFetchResponse = { if (client.fetchCalls.size == 1) awaitCancellation() }
        val service = startService()
        login()
        runCurrent()
        prefs.beforeSetValidators = {
            prefs.beforeSetValidators = {}
            userFlow.value = null
            yield()
        }
        service.reconcileCurrentCountry()
        advanceUntilIdle()

        assertFalse(prefs.isHiddenFilmsMigrated("pl"))
    }
}
