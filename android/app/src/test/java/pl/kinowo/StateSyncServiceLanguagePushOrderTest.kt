package pl.kinowo

import java.io.IOException
import kotlinx.coroutines.CompletableDeferred
import kotlinx.coroutines.launch
import kotlinx.coroutines.test.UnconfinedTestDispatcher
import kotlinx.coroutines.test.advanceTimeBy
import kotlinx.coroutines.test.advanceUntilIdle
import kotlinx.coroutines.test.runCurrent
import kotlinx.coroutines.test.runTest
import org.junit.Assert.assertEquals
import org.junit.Assert.assertNull
import org.junit.Test
import kotlinx.coroutines.ExperimentalCoroutinesApi

/** Language pushes in flight: ordering, pick-backs and picks made during a fetch. */
@OptIn(ExperimentalCoroutinesApi::class)
class StateSyncServiceLanguagePushOrderTest : StateSyncServiceTestBase() {

    /** Picking back while another pick's push is in flight, when that push
     *  then fails AFTER the server applied it: the account now holds the
     *  abandoned pick, so the pick-back must stay pending and win the next
     *  reconcile. Mirrors iOS. */
    @Test
    fun aPickBackSurvivesAnInFlightPushThatFailsAfterLanding() = runTest(UnconfinedTestDispatcher()) {
        val service = signInHoldingAccountLanguage("de")

        val gate = CompletableDeferred<Unit>()
        languageClient.beforePushResponse = { gate.await(); throw IOException("connection lost") }
        prefs.setLanguageTag("es")
        advanceTimeBy(500)
        runCurrent()
        prefs.setLanguageTag("de")
        runCurrent()
        gate.complete(Unit)
        runCurrent()
        languageClient.beforePushResponse = {}
        assertEquals("es", languageClient.remote) // the lost push landed

        service.reconcileCurrentCountry()
        advanceUntilIdle()

        assertEquals("de", prefs.languageState.value)
        assertEquals("de", languageClient.remote)
    }

    /** A pick made while another pick's push is still on the wire waits for
     *  it: two PUTs in flight at once could land in either order, leaving the
     *  account on the older pick. One push at a time; the latest pick wins.
     *  Mirrors iOS. */
    @Test
    fun languagePushesAreSentOneAtATimeAndTheLatestWins() = runTest(UnconfinedTestDispatcher()) {
        signInHoldingAccountLanguage("de")

        val gate = holdLanguagePushResponses()
        prefs.setLanguageTag("es")
        advanceTimeBy(500)
        runCurrent()
        prefs.setLanguageTag("fr")
        advanceTimeBy(1_000)
        runCurrent()
        assertEquals(1, languageClient.pushAttempts)
        gate.complete(Unit)
        advanceUntilIdle()

        assertEquals("fr", languageClient.remote)
        assertEquals(1, languageClient.maxPushesInFlight)
        assertEquals(listOf("es", "fr"), languageClient.pushes)
    }

    /** A pick whose debounce ends while an earlier pick's push is on the wire
     *  waits for that push — and is still sent when that push FAILS: the
     *  failure was the older pick's, not this one's. Mirrors iOS. */
    @Test
    fun aPickWaitingOnAFailedPushIsSentAfterIt() = runTest(UnconfinedTestDispatcher()) {
        signInHoldingAccountLanguage("de")

        val gate = CompletableDeferred<Unit>()
        languageClient.beforePushResponse = { gate.await(); throw IOException("connection lost") }
        prefs.setLanguageTag("es")
        advanceTimeBy(500)
        runCurrent()
        languageClient.beforePushResponse = {}
        prefs.setLanguageTag("fr")
        advanceTimeBy(1_000)
        runCurrent()
        gate.complete(Unit)
        advanceUntilIdle()

        assertEquals("fr", languageClient.remote)
        assertEquals(listOf("fr"), languageClient.pushes)
        assertNull(prefs.pendingLanguagePush())
    }

    /** A pick made AND sent while a reconcile's fetch is on the wire: the
     *  fetch's answer predates it, so adopting that answer would put the
     *  account's older pick back over the one it just confirmed. Mirrors iOS. */
    @Test
    fun aPickSentDuringAReconcileFetchSurvivesItsAnswer() = runTest(UnconfinedTestDispatcher()) {
        val service = signInHoldingAccountLanguage("de")

        val gate = CompletableDeferred<Unit>()
        languageClient.beforeFetchResponse = { gate.await() }
        launch { service.reconcileCurrentCountry() }
        runCurrent() // the fetch has read "de" and is parked
        prefs.setLanguageTag("es")
        advanceTimeBy(500)
        runCurrent()
        assertEquals("es", languageClient.remote)
        gate.complete(Unit)
        advanceUntilIdle()

        assertEquals("es", prefs.languageState.value)
        assertEquals("es", languageClient.remote)
    }

    /** Picking pl, then es, then pl again while the first pl is on the wire,
     *  with another device picking en in between: the final pl is a NEW pick,
     *  newer than en, even though it equals the value just confirmed — it must
     *  be sent, not taken as already done. Mirrors iOS. */
    @Test
    fun aRepeatedPickMadeWhileItsTwinIsOnTheWireIsSentAgain() = runTest(UnconfinedTestDispatcher()) {
        signInHoldingAccountLanguage("de")

        val gate = holdLanguagePushResponses()
        prefs.setLanguageTag("pl")
        advanceTimeBy(500)
        runCurrent() // pl applied, its response on the wire
        languageClient.beforePushResponse = {}
        prefs.setLanguageTag("es")
        runCurrent()
        languageClient.remote = "en" // another device
        prefs.setLanguageTag("pl")
        advanceTimeBy(500)
        runCurrent()
        gate.complete(Unit)
        advanceUntilIdle()

        assertEquals("pl", languageClient.remote)
    }

    /** Picking back to the account's language INSIDE the debounce — nothing
     *  has been sent yet — leaves nothing to push, as on iOS. Only a push
     *  already on the wire makes the pick-back worth sending. */
    @Test
    fun pickingBackInsideTheDebounceSendsNothing() = runTest(UnconfinedTestDispatcher()) {
        signInHoldingAccountLanguage("de")

        prefs.setLanguageTag("es")
        advanceTimeBy(100)
        runCurrent()
        prefs.setLanguageTag("de")
        advanceTimeBy(1_000)
        runCurrent()

        assertEquals(0, languageClient.pushAttempts)
        assertNull(prefs.pendingLanguagePush())
    }

    /** Picking back to the account's language while another pick's push is
     *  still in flight: the pick-back matches what the account held when it
     *  was made, so nothing was sent for it, and the in-flight push then left
     *  the server on the abandoned pick. The final pick must win. Mirrors iOS. */
    @Test
    fun pickingBackWhileAPushIsInFlightEndsOnTheFinalPick() = runTest(UnconfinedTestDispatcher()) {
        signInHoldingAccountLanguage("de")

        val gate = holdLanguagePushResponses()
        prefs.setLanguageTag("es")
        advanceTimeBy(500)
        runCurrent()
        assertEquals(1, languageClient.pushAttempts)
        prefs.setLanguageTag("de")
        runCurrent()
        languageClient.beforePushResponse = {}
        gate.complete(Unit)
        advanceTimeBy(500)
        runCurrent()

        assertEquals("de", languageClient.remote)
    }

    /** A pick made while the LOGIN reconcile's fetch is in flight: the
     *  observer used to start only after that reconcile, so the pick was never
     *  marked pending and the account's older value overwrote it. Mirrors iOS. */
    @Test
    fun aPickDuringTheLoginFetchIsKeptAndPushed() = runTest(UnconfinedTestDispatcher()) {
        languageClient.remote = "de"
        val gate = CompletableDeferred<Unit>()
        languageClient.beforeFetch = { gate.await() }
        startService()
        login()
        runCurrent()

        prefs.setLanguageTag("es")
        runCurrent()
        languageClient.beforeFetch = {}
        gate.complete(Unit)
        advanceTimeBy(1_000)
        runCurrent()

        assertEquals("es", prefs.languageState.value)
        assertEquals("es", languageClient.remote)
    }

    /** A genuine logout forgets the unsent pick — the next sign-in may be a
     *  different account, which must not inherit it. */
    @Test
    fun logoutForgetsAnUnsentLanguagePick() = runTest(UnconfinedTestDispatcher()) {
        signInHoldingAccountLanguage("de")
        languageClient.shouldFailPush = true
        prefs.setLanguageTag("es")
        runCurrent()
        assertEquals("es", prefs.pendingLanguagePush())

        userFlow.value = null
        advanceUntilIdle()

        assertNull(prefs.pendingLanguagePush())
    }
}
