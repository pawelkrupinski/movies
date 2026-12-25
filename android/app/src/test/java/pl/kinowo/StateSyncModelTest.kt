package pl.kinowo

import kotlinx.coroutines.ExperimentalCoroutinesApi
import org.junit.Assert.fail
import org.junit.Test
import org.junit.runner.RunWith
import org.robolectric.RobolectricTestRunner
import org.robolectric.annotation.Config
import pl.kinowo.auth.StateSyncService

/**
 * Model-based test of [StateSyncService]: seeded random sequences of what a
 * user, the network and the account's other devices do, checked against the
 * sync's invariants. The same alphabet and invariants run against iOS
 * (`StateSyncModelTests`) and the web (`HiddenFilmsSyncModelSpec`).
 *
 * THE ALPHABET: switch country, hide, a hide the server refuses for good (a
 * title over its length bound), unhide, clear, login, logout, resume (a
 * reconcile — the server answers 304 or 200 by its own content validator),
 * another device hiding / unhiding a title, the network going down, the
 * network coming back (reconnect + resume), a local language pick, another
 * device's language pick, and a stall / release of the responses on the wire
 * (so events interleave with requests the server applied but the device
 * hasn't heard back from).
 *
 * THE INVARIANTS:
 *  1. No title crosses countries: a title hidden in one country never reaches
 *     another country's server bucket (checked after EVERY event) or local list.
 *  2. Convergence: once the network is up, signed in and every country has been
 *     reconciled, each country's local list IS its server list, and the local
 *     language IS the account's.
 *  3. No op lost: an edit made while signed in reaches the server — a hide stays
 *     hidden, an unhide/clear stays unhidden — unless something later
 *     legitimately overrides it (a later edit, another device). Edits still
 *     queued at a logout are the exception every client makes: a logout
 *     forgets what the account was owed, so their titles are unconstrained.
 *     The same holds for the last language pick made while signed in.
 *
 * A failure prints the seed, the minimised sequence and the violation; paste
 * the sequence into a regression test beside [aLanguagePickQueuedAtLogout].
 */
@OptIn(ExperimentalCoroutinesApi::class)
@RunWith(RobolectricTestRunner::class)
@Config(sdk = [34])
class StateSyncModelTest {

    @Test
    fun randomSequencesKeepTheSyncInvariants() {
        val seeds = System.getProperty("kinowo.syncModelSeeds")?.toLongOrNull() ?: DefaultSeeds
        for (seed in 1L..seeds) {
            val events = SyncModel.generate(seed)
            val violation = SyncModel.violationOf(events) ?: continue
            val minimal = SyncModel.minimise(events)
            fail("seed=$seed violates the sync model: ${SyncModel.violationOf(minimal)}\n" +
                "minimised sequence (${minimal.size} of ${events.size} events):\n  " +
                minimal.joinToString(",\n  ") + "\nfull-sequence violation: $violation")
        }
    }

    // Pinned shapes of the historical bugs, so they run on every build whatever
    // the seeds happen to generate: a write that failed offline (the pending-ops
    // queue, ec3af46b0), and a language pick still unsent at a logout.
    @Test
    fun aFailedUnhideIsResentAfterReconnect() {
        val events = listOf(SessionEvent.Login, HiddenFilmsEvent.Hide, NetworkEvent.NetworkDown, HiddenFilmsEvent.Unhide(0),
            NetworkEvent.Reconnect)
        SyncModel.violationOf(events)?.let { fail(it) }
    }

    @Test
    fun aLanguagePickQueuedAtLogout() {
        val events = listOf(SessionEvent.Login, NetworkEvent.NetworkDown, LanguageEvent.PickLanguage("de"), SessionEvent.Logout,
            NetworkEvent.Reconnect)
        SyncModel.violationOf(events)?.let { fail(it) }
    }

    /** A hide refused for good sat at the head of the queue forever, holding
     *  every later edit back and the list off the server's. */
    @Test
    fun aRefusedHideDoesNotHoldTheQueue() {
        val events = listOf(SessionEvent.Login, HiddenFilmsEvent.HideRefused, HiddenFilmsEvent.Hide, SessionEvent.Resume)
        SyncModel.violationOf(events)?.let { fail(it) }
    }

    /** Seed 768: a pick back to the account's language after another pick's
     *  push FAILED was dropped as "nothing to send" — but a failed push leaves
     *  the account unknown (another device had moved it on meanwhile). */
    @Test
    fun aPickBackAfterAFailedPushIsStillSent() {
        val events = listOf(LanguageEvent.RemoteLanguage("de"), SessionEvent.Login, NetworkEvent.NetworkDown,
            LanguageEvent.PickLanguage("es"), LanguageEvent.RemoteLanguage("pl"), LanguageEvent.PickLanguage("de"))
        SyncModel.violationOf(events)?.let { fail(it) }
    }

    // Shapes the stall/release events found, pinned whatever the seeds generate.

    /** Seed 49: a pick sent while a reconcile's fetch was on the wire lost to
     *  that fetch's older answer. */
    @Test
    fun aPickSentDuringAStalledFetchSurvivesItsAnswer() {
        val events = listOf(NetworkEvent.Stall, SessionEvent.Login, LanguageEvent.PickLanguage("de"), SessionEvent.SwitchCountry("de"),
            SessionEvent.Logout, SessionEvent.SwitchCountry("de"), SessionEvent.Login, LanguageEvent.PickLanguage("en"))
        SyncModel.violationOf(events)?.let { fail(it) }
    }

    /** Seed 1054: a write on the wire at a logout dequeued the next session's clear. */
    @Test
    fun aStalledWriteAcrossALogoutKeepsTheNextSessionsClear() {
        val events = listOf(SessionEvent.Login, NetworkEvent.Stall, HiddenFilmsEvent.Hide, SessionEvent.Logout, SessionEvent.Login,
            HiddenFilmsEvent.Clear)
        SyncModel.violationOf(events)?.let { fail(it) }
    }

    /** Seed 1532: a repeated pick made while its twin was on the wire was taken
     *  as already sent. */
    @Test
    fun aRepeatedPickDuringAStalledPushIsSentAgain() {
        val events = listOf(NetworkEvent.Stall, SessionEvent.Login, LanguageEvent.PickLanguage("pl"), LanguageEvent.PickLanguage("es"),
            LanguageEvent.RemoteLanguage("en"), LanguageEvent.PickLanguage("pl"))
        SyncModel.violationOf(events)?.let { fail(it) }
    }

    private companion object {
        /** A push-sized run; the nightly one passes `-PsyncModelSeeds`. */
        const val DefaultSeeds = 200L
    }
}
