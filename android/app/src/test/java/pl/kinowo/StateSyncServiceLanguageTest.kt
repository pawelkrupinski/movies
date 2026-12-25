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
import org.junit.Assert.assertEquals
import org.junit.Assert.assertNull
import org.junit.Test
import pl.kinowo.auth.StateSyncService
import pl.kinowo.auth.UserProfile
import kotlinx.coroutines.ExperimentalCoroutinesApi

/** The account-language sync: login restore, picks, adoption and refused or failed pushes. */
@OptIn(ExperimentalCoroutinesApi::class)
class StateSyncServiceLanguageTest : StateSyncServiceTestBase() {

    /** A second non-null user emission (session re-check returning a changed
     *  profile) restarts the sync job rather than stacking a second one, so a
     *  local change is still pushed exactly once. */
    @Test
    fun aRepeatedLoginEmissionDoesNotDoubleTheLanguagePush() = runTest(UnconfinedTestDispatcher()) {
        startService()
        login()
        advanceUntilIdle()
        userFlow.value = UserProfile(displayName = "Test Renamed", email = "test@test.com", provider = "google")
        advanceUntilIdle()
        languageClient.pushes.clear()

        prefs.setLanguageTag("de")
        advanceTimeBy(500)
        runCurrent()

        assertEquals(1, languageClient.pushes.size)
    }

    /** A reconcile cancelled mid-fetch (the ViewModel cleared on a country
     *  switch) must propagate the cancellation, not return as if it finished. */
    @Test
    fun aCancelledReconcileDoesNotCompleteNormally() = runTest(UnconfinedTestDispatcher()) {
        prefs.countryState.value = "pl"
        val service = startService()
        login()
        advanceUntilIdle()
        client.beforeFetch = { kotlinx.coroutines.awaitCancellation() }
        var completedNormally = false
        val job = launch { service.reconcileCurrentCountry(); completedNormally = true }
        runCurrent()

        job.cancel()
        runCurrent()

        assertEquals(false, completedNormally)
    }

    // ── Language sync — a scalar, so no migration-flag dance, and its own
    // fetch/push via LanguageClient (HiddenFilmsClient's response never
    // carries it) ────────────────────────────────────────────────────────

    /** The account's pick is restored regardless of the per-country migration
     *  flags — this is the very first merge (flags unset), which the sets'
     *  union path shares, but language must not wait for a second login. */
    @Test
    fun loginRestoresAccountLanguage() = runTest(UnconfinedTestDispatcher()) {
        signInHoldingAccountLanguage("de")

        assertEquals("de", prefs.languageState.value)
    }

    /** The account has no pick yet, but this device does (set before login,
     *  e.g. while anonymous) — it gets adopted as the account's, same
     *  "migrate this device's local state up" spirit as the sets. */
    @Test
    fun loginPushesLocalExplicitLanguageWhenAccountHasNone() = runTest(UnconfinedTestDispatcher()) {
        prefs.languageState.value = "es"
        languageClient.remote = null
        startService()
        login()
        advanceUntilIdle()

        assertEquals("es", languageClient.pushes.lastOrNull())
    }

    /** Neither side has an explicit pick — nothing to restore or stamp onto
     *  the account, and no push at all: unlike the sets, language reconcile
     *  makes no fixed first write. */
    @Test
    fun loginLeavesNoLanguageAloneWhenNeitherSideHasAPick() = runTest(UnconfinedTestDispatcher()) {
        languageClient.remote = null
        startService()
        login()
        advanceUntilIdle()

        assertNull(prefs.languageState.value)
        assertNull(languageClient.pushes.lastOrNull())
    }

    /** A pick made while a refused pick's replacement is being fetched is
     *  newer than the account's value: it stays, and is sent. */
    @Test
    fun aPickMadeWhileARefusedPicksReplacementIsFetchedIsKeptAndSent() = runTest(UnconfinedTestDispatcher()) {
        signInHoldingAccountLanguage("en")

        languageClient.refusePush = true
        val held = CompletableDeferred<Unit>()
        languageClient.beforeFetch = { held.await() }
        prefs.setLanguageTag("xx")
        advanceTimeBy(500)
        runCurrent() // refused; the replacement fetch is on the wire

        languageClient.refusePush = false
        languageClient.beforeFetch = {}
        prefs.setLanguageTag("de")
        held.complete(Unit)
        advanceTimeBy(500)
        advanceUntilIdle()

        assertEquals("de", prefs.languageState.value)
        assertEquals("de", languageClient.remote)
    }

    /** A pick made AFTER login (not just the merge-on-login case above)
     *  reaches the server too, through language's own debounced push. */
    @Test
    fun languagePickAfterLoginIsPushed() = runTest(UnconfinedTestDispatcher()) {
        startService()
        login()
        advanceUntilIdle() // merge completes; the post-merge baseline is dropped
        languageClient.pushes.clear() // ignore any merge-time push

        prefs.setLanguageTag("de")
        advanceTimeBy(500) // past the 400 ms debounce window
        runCurrent()

        assertEquals("de", languageClient.pushes.lastOrNull())
    }

    /** A pick recreates the activity, whose onResume reconciles inside the
     *  400 ms push debounce: the fetch still returns the account's OLDER pick.
     *  It used to be written over the new one (and pushed back) — the pending
     *  pick must win and reach the server instead. Mirrors iOS. */
    @Test
    fun reconcileRightAfterAPickKeepsThePickAndPushesIt() = runTest(UnconfinedTestDispatcher()) {
        val service = signInHoldingAccountLanguage("de")
        assertEquals("de", prefs.languageState.value)

        prefs.setLanguageTag("es")
        service.reconcileCurrentCountry()
        advanceTimeBy(1_000)
        runCurrent()

        assertEquals("es", prefs.languageState.value)
        assertEquals("es", languageClient.remote)
        assertEquals(listOf("es"), languageClient.pushes)
    }

    /** Adopting the account's pick on a resume reconcile (another device
     *  changed it) is not a local pick: it must not be echoed back. */
    @Test
    fun adoptingTheAccountLanguageDoesNotPushItBack() = runTest(UnconfinedTestDispatcher()) {
        val service = signInHoldingAccountLanguage("de")

        languageClient.remote = "pl"
        service.reconcileCurrentCountry()
        advanceTimeBy(1_000)
        runCurrent()

        assertEquals("pl", prefs.languageState.value)
        assertEquals(emptyList<String>(), languageClient.pushes)
    }

    /** A push the server rejected is still pending: the next reconcile
     *  retries it rather than adopting the account's older value. */
    @Test
    fun aFailedLanguagePushIsRetriedOnTheNextReconcile() = runTest(UnconfinedTestDispatcher()) {
        val service = signInHoldingAccountLanguage("de")

        languageClient.shouldFailPush = true
        prefs.setLanguageTag("es")
        advanceTimeBy(500)
        runCurrent()
        assertEquals(1, languageClient.pushAttempts)

        languageClient.shouldFailPush = false
        service.reconcileCurrentCountry()

        assertEquals("es", prefs.languageState.value)
        assertEquals("es", languageClient.remote)
    }

    /** A push the server refuses for good (a language it does not know) can
     *  never land: kept pending, it was re-pushed on every reconcile and the
     *  account's own pick never came back. It is dropped, and the account's
     *  pick adopted, without pushing the refused one again. */
    @Test
    fun aLanguagePushRefusedForGoodIsDroppedForTheAccountsPick() = runTest(UnconfinedTestDispatcher()) {
        val service = signInHoldingAccountLanguage("de")

        languageClient.refusePush = true
        prefs.setLanguageTag("es")
        advanceTimeBy(500)
        runCurrent()
        advanceUntilIdle()
        assertEquals(1, languageClient.pushAttempts)
        assertEquals("de", prefs.languageState.value)

        service.reconcileCurrentCountry()
        assertEquals("de", prefs.languageState.value)
        assertEquals("the refused pick must not be pushed again", 1, languageClient.pushAttempts)
    }

    /** A pick whose push failed survives a relaunch: the next session's login
     *  reconcile pushes it instead of restoring the account's older value. */
    @Test
    fun aFailedLanguagePushSurvivesARelaunch() = runTest(UnconfinedTestDispatcher()) {
        signInHoldingAccountLanguage("de")
        languageClient.shouldFailPush = true
        prefs.setLanguageTag("es")
        advanceTimeBy(500)
        runCurrent()
        languageClient.shouldFailPush = false

        // Relaunch: the same persisted prefs, a fresh service and a restored session.
        val relaunchedUser = MutableStateFlow<UserProfile?>(null)
        StateSyncService(prefs, relaunchedUser, client, languageClient, backgroundScope).start()
        relaunchedUser.value = userFlow.value
        advanceUntilIdle()

        assertEquals("es", languageClient.remote)
        assertEquals("es", prefs.languageState.value)
    }
}
