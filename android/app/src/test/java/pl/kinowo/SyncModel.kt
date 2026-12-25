package pl.kinowo

import kotlinx.coroutines.CompletableDeferred
import kotlinx.coroutines.CoroutineScope
import kotlinx.coroutines.ExperimentalCoroutinesApi
import kotlinx.coroutines.Job
import kotlinx.coroutines.cancel
import kotlinx.coroutines.flow.MutableStateFlow
import kotlinx.coroutines.launch
import kotlinx.coroutines.test.TestScope
import kotlinx.coroutines.test.UnconfinedTestDispatcher
import kotlinx.coroutines.test.advanceTimeBy
import kotlinx.coroutines.test.advanceUntilIdle
import kotlinx.coroutines.test.runCurrent
import kotlinx.coroutines.test.runTest
import pl.kinowo.auth.StateSyncService
import pl.kinowo.auth.UserProfile
import pl.kinowo.data.HiddenFilmsOp
import java.util.Random

/** One step of a generated sequence. Picks are indices resolved against the
 *  state at the moment the event runs, so a shrunk sequence stays runnable. */
sealed interface SyncEvent

/** Hides, unhides and clears, made on this device or on another one. */
sealed interface HiddenFilmsEvent : SyncEvent {
    data object Hide : HiddenFilmsEvent
    /** A hide the server refuses for good: a title over its length bound. */
    data object HideRefused : HiddenFilmsEvent
    data class Unhide(val pick: Int) : HiddenFilmsEvent
    data object Clear : HiddenFilmsEvent
    data class RemoteHide(val country: String) : HiddenFilmsEvent
    data class RemoteUnhide(val country: String, val pick: Int) : HiddenFilmsEvent
}

/** Language picks, made on this device or on another one. */
sealed interface LanguageEvent : SyncEvent {
    data class PickLanguage(val language: String) : LanguageEvent
    data class RemoteLanguage(val language: String) : LanguageEvent
}

/** What the user does to the session and the app. */
sealed interface SessionEvent : SyncEvent {
    data class SwitchCountry(val country: String) : SessionEvent
    data object Login : SessionEvent
    data object Logout : SessionEvent
    data object Resume : SessionEvent
}

/** What the network does to the requests. */
sealed interface NetworkEvent : SyncEvent {
    data object NetworkDown : NetworkEvent
    data object Reconnect : NetworkEvent
    /** From now on every response is held on the wire — the server has
     *  applied the request, the device hasn't heard back — so the events
     *  after it interleave with requests in flight. */
    data object Stall : NetworkEvent
    /** Every held response arrives. */
    data object Release : NetworkEvent
}

@OptIn(ExperimentalCoroutinesApi::class)
object SyncModel {
    /** Two countries that share one web origin in production (showtimes.cc). */
    val Countries = listOf("uk", "de")
    private val Languages = listOf("en", "de", "pl", "es")
    private const val Length = 30

    /** One draw's source of randomness, with the alphabet's own pick helpers. */
    private class Roll(val random: Random) {
        fun country() = Countries[random.nextInt(Countries.size)]
        fun language() = Languages[random.nextInt(Languages.size)]
        fun pick() = random.nextInt(8)
    }

    /** Each event with its weight: a draw lands on an event in proportion to it. */
    private val Alphabet: List<Pair<Int, (Roll) -> SyncEvent>> = listOf(
        18 to { HiddenFilmsEvent.Hide },
        2 to { HiddenFilmsEvent.HideRefused },
        12 to { roll -> HiddenFilmsEvent.Unhide(roll.pick()) },
        4 to { HiddenFilmsEvent.Clear },
        10 to { roll -> SessionEvent.SwitchCountry(roll.country()) },
        7 to { SessionEvent.Login },
        5 to { SessionEvent.Logout },
        8 to { SessionEvent.Resume },
        5 to { roll -> HiddenFilmsEvent.RemoteHide(roll.country()) },
        3 to { roll -> HiddenFilmsEvent.RemoteUnhide(roll.country(), roll.pick()) },
        7 to { NetworkEvent.NetworkDown },
        8 to { NetworkEvent.Reconnect },
        7 to { roll -> LanguageEvent.PickLanguage(roll.language()) },
        4 to { roll -> LanguageEvent.RemoteLanguage(roll.language()) },
        4 to { NetworkEvent.Stall },
        4 to { NetworkEvent.Release },
    )

    fun generate(seed: Long): List<SyncEvent> {
        val roll = Roll(Random(seed))
        return List(Length) { eventFor(roll) }
    }

    private fun eventFor(roll: Roll): SyncEvent {
        var remaining = roll.random.nextInt(Alphabet.sumOf { it.first })
        for ((weight, make) in Alphabet) {
            if (remaining < weight) return make(roll)
            remaining -= weight
        }
        error("the draw is below the alphabet's total weight")
    }

    /** Greedily drop events while the sequence still violates the model. */
    fun minimise(events: List<SyncEvent>): List<SyncEvent> {
        var current = events
        var shrunk = true
        while (shrunk) {
            shrunk = false
            for (i in current.indices.reversed()) {
                val candidate = current.filterIndexed { index, _ -> index != i }
                if (violationOf(candidate) != null) { current = candidate; shrunk = true; break }
            }
        }
        return current
    }

    /** Run [events] and then settle; the first invariant broken, or null. */
    fun violationOf(events: List<SyncEvent>): String? {
        var violation: String? = null
        runTest(UnconfinedTestDispatcher()) { violation = Run(this).play(events) }
        return violation
    }

    private class Run(private val test: TestScope) {
        private val prefs = FakeSyncPrefs().also { it.countryState.value = Countries.first() }
        private val client = FakeHiddenFilmsClient()
        private val languageClient = FakeLanguageClient()
        private val user = MutableStateFlow<UserProfile?>(null)

        /** Completed at the next [NetworkEvent.Release]; every response waits on
         *  it while set. */
        private var stall: CompletableDeferred<Unit>? = null
        /** Language requests held by [stall] right now. */
        private var languageHeldCount = 0

        init {
            session(signedIn = false)
            val held: suspend () -> Unit = { stall?.await() }
            val languageHeld: suspend () -> Unit = {
                stall?.let { gate -> languageHeldCount++; try { gate.await() } finally { languageHeldCount-- } }
            }
            client.beforeFetchResponse = held
            client.beforeWriteResponse = held
            languageClient.beforeFetchResponse = languageHeld
            languageClient.beforePushResponse = languageHeld
        }
        private var serviceScope: CoroutineScope? = null
        private lateinit var service: StateSyncService

        private var signedIn = false
        private var minted = 0
        private val mustHave = Countries.associateWith { mutableSetOf<String>() }
        private val mustNotHave = Countries.associateWith { mutableSetOf<String>() }
        private var expectedLanguage: String? = null

        private val country: String get() = prefs.countryState.value ?: Countries.first()

        /** The app rebuilds the service (a new ViewModel graph) on a country
         *  switch, cancelling whatever the old one had in flight. */
        private fun rebuild() {
            serviceScope?.cancel()
            val scope = CoroutineScope(test.backgroundScope.coroutineContext + Job(test.backgroundScope.coroutineContext[Job]))
            serviceScope = scope
            service = StateSyncService(prefs, user, client, languageClient, scope).also { it.start() }
        }

        suspend fun play(events: List<SyncEvent>): String? {
            rebuild()
            events.forEachIndexed { index, event ->
                apply(event)
                quiesce()
                isolationViolation()?.let { return "after event #$index $event: $it" }
            }
            settle()
            return isolationViolation() ?: convergenceViolation()
        }

        private suspend fun apply(event: SyncEvent) {
            when (event) {
                is HiddenFilmsEvent -> applyHiddenFilms(event)
                is LanguageEvent -> applyLanguage(event)
                is SessionEvent -> applySession(event)
                is NetworkEvent -> applyNetwork(event)
            }
        }

        private suspend fun applyHiddenFilms(event: HiddenFilmsEvent) {
            when (event) {
                HiddenFilmsEvent.Hide -> hide()
                HiddenFilmsEvent.HideRefused -> hideRefused()
                is HiddenFilmsEvent.Unhide -> unhide(event)
                HiddenFilmsEvent.Clear -> clear()
                is HiddenFilmsEvent.RemoteHide -> remoteHide(event)
                is HiddenFilmsEvent.RemoteUnhide -> remoteUnhide(event)
            }
        }

        private suspend fun applyLanguage(event: LanguageEvent) {
            when (event) {
                is LanguageEvent.PickLanguage -> pickLanguage(event)
                is LanguageEvent.RemoteLanguage -> remoteLanguage(event)
            }
        }

        private suspend fun applySession(event: SessionEvent) {
            when (event) {
                is SessionEvent.SwitchCountry -> { prefs.countryState.value = event.country; rebuild() }
                SessionEvent.Login -> login()
                SessionEvent.Logout -> logout()
                SessionEvent.Resume -> resume()
            }
        }

        private fun applyNetwork(event: NetworkEvent) {
            when (event) {
                NetworkEvent.NetworkDown -> network(up = false)
                NetworkEvent.Reconnect -> { network(up = true); resume() }
                NetworkEvent.Stall -> if (stall == null) stall = CompletableDeferred()
                NetworkEvent.Release -> release()
            }
        }

        private suspend fun hide() {
            val title = "$country-${++minted}"
            prefs.setHiddenFilms(country, prefs.hiddenFilmsFor(country) + title)
            service.hide(country, title)
            if (signedIn) expect(country, title, hidden = true)
        }

        private suspend fun hideRefused() {
            // The server never stores it, so it must end up nowhere.
            val title = "$country-${++minted}-" + "x".repeat(FakeHiddenFilmsClient.MaxTitleLength)
            prefs.setHiddenFilms(country, prefs.hiddenFilmsFor(country) + title)
            service.hide(country, title)
            expect(country, title, hidden = false)
        }

        private suspend fun unhide(event: HiddenFilmsEvent.Unhide) {
            val local = prefs.hiddenFilmsFor(country).sorted()
            if (local.isEmpty()) return
            val title = local[event.pick % local.size]
            prefs.setHiddenFilms(country, local.toSet() - title)
            service.unhide(country, title)
            if (signedIn) expect(country, title, hidden = false)
        }

        private suspend fun clear() {
            val local = prefs.hiddenFilmsFor(country)
            prefs.setHiddenFilms(country, emptySet())
            service.clear(country)
            if (signedIn) {
                mustNotHave.getValue(country) += local + mustHave.getValue(country)
                mustHave.getValue(country).clear()
            }
        }

        private fun login() {
            session(signedIn = true)
            user.value = UserProfile(displayName = "Model", email = "model@example.com", provider = "google")
            signedIn = true
        }

        private suspend fun logout() {
            // What the account is still owed is forgotten with the session.
            if (signedIn) Countries.forEach { forgetOwedOps(it) }
            if (signedIn && prefs.pendingLanguagePush() != null) expectedLanguage = null
            session(signedIn = false)
            user.value = null
            signedIn = false
        }

        private suspend fun forgetOwedOps(country: String) {
            prefs.pendingHiddenFilmsOps(country).forEach { op ->
                when (op) {
                    is HiddenFilmsOp.Hide -> unconstrain(country, op.title)
                    is HiddenFilmsOp.Unhide -> unconstrain(country, op.title)
                    HiddenFilmsOp.Clear -> { mustHave.getValue(country).clear(); mustNotHave.getValue(country).clear() }
                }
            }
        }

        private suspend fun remoteHide(event: HiddenFilmsEvent.RemoteHide) {
            val title = "${event.country}-r${++minted}"
            client.remote[event.country] = (client.remote[event.country] ?: emptySet()) + title
            // A clear this device still owes the account lands after it,
            // and a clear empties the bucket: last writer wins.
            if (HiddenFilmsOp.Clear !in prefs.pendingHiddenFilmsOps(event.country)) expect(event.country, title, hidden = true)
        }

        private fun remoteUnhide(event: HiddenFilmsEvent.RemoteUnhide) {
            val remote = (client.remote[event.country] ?: emptySet()).sorted()
            if (remote.isEmpty()) return
            val title = remote[event.pick % remote.size]
            client.remote[event.country] = remote.toSet() - title
            // A first sync's union may legitimately bring it back.
            unconstrain(event.country, title)
        }

        private suspend fun pickLanguage(event: LanguageEvent.PickLanguage) {
            // Picking the language already on screen changes nothing —
            // a picker only reports a CHANGE.
            if (prefs.languageState.value == event.language) return
            prefs.setLanguageTag(event.language)
            // Signed out, the account's own pick wins at the next login.
            expectedLanguage = if (signedIn) event.language else null
        }

        private suspend fun remoteLanguage(event: LanguageEvent.RemoteLanguage) {
            languageClient.remote = event.language
            // A pick this device still owes the account is newer; and
            // one this device's request already on the wire races —
            // last writer wins, there is no conditional PUT.
            expectedLanguage =
                if (prefs.pendingLanguagePush() != null || languageHeldCount > 0) null else event.language
        }

        private fun resume() {
            serviceScope!!.launch { service.reconcileCurrentCountry() }
        }

        /** Let everything the event started run out — past the service's
         *  400 ms language debounce too: it runs in the background scope,
         *  whose delays `advanceUntilIdle` alone never advances. */
        private fun quiesce() {
            test.advanceUntilIdle()
            test.advanceTimeBy(1_000)
            test.runCurrent()
            test.advanceUntilIdle()
        }

        /** What the server makes of this device's session cookie. */
        private fun session(signedIn: Boolean) {
            client.signedIn = signedIn
            languageClient.signedIn = signedIn
        }

        private fun network(up: Boolean) {
            client.shouldFailFetch = !up
            client.shouldFailWrite = !up
            languageClient.shouldFailFetch = !up
            languageClient.shouldFailPush = !up
        }

        private fun expect(country: String, title: String, hidden: Boolean) {
            if (hidden) { mustHave.getValue(country) += title; mustNotHave.getValue(country) -= title }
            else { mustNotHave.getValue(country) += title; mustHave.getValue(country) -= title }
        }

        private fun unconstrain(country: String, title: String) {
            mustHave.getValue(country) -= title
            mustNotHave.getValue(country) -= title
        }

        /** Network up, signed in, every country reconciled — twice, so a first
         *  sync's union pushes have landed before anything is compared. */
        private fun release() {
            stall?.complete(Unit)
            stall = null
        }

        private suspend fun settle() {
            release()
            network(up = true)
            if (!signedIn) apply(SessionEvent.Login)
            quiesce()
            repeat(2) {
                Countries.forEach { c -> apply(SessionEvent.SwitchCountry(c)); quiesce() }
            }
        }

        private suspend fun isolationViolation(): String? {
            Countries.forEach { c ->
                val foreignRemote = (client.remote[c] ?: emptySet()).filterNot { it.startsWith("$c-") }
                if (foreignRemote.isNotEmpty()) return "server bucket '$c' holds another country's titles $foreignRemote"
                val foreignLocal = prefs.hiddenFilmsFor(c).filterNot { it.startsWith("$c-") }
                if (foreignLocal.isNotEmpty()) return "local list '$c' holds another country's titles $foreignLocal"
            }
            return null
        }

        private suspend fun convergenceViolation(): String? {
            Countries.forEach { c ->
                val local = prefs.hiddenFilmsFor(c)
                val remote = client.remote[c] ?: emptySet()
                if (local != remote) return "after settling, '$c' local $local != server $remote"
                val lost = mustHave.getValue(c) - remote
                if (lost.isNotEmpty()) return "after settling, '$c' lost hides $lost (server $remote)"
                val resurrected = mustNotHave.getValue(c).intersect(remote)
                if (resurrected.isNotEmpty()) return "after settling, '$c' resurrected unhidden $resurrected"
            }
            val local = prefs.languageState.value
            if (languageClient.remote != null && local != languageClient.remote)
                return "after settling, local language $local != account's ${languageClient.remote}"
            if (expectedLanguage != null && languageClient.remote != expectedLanguage)
                return "after settling, the account's language is ${languageClient.remote}, expected the last pick $expectedLanguage"
            return null
        }
    }
}
