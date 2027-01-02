package pl.kinowo.auth

import kotlinx.coroutines.flow.firstOrNull
import pl.kinowo.runCatchingCancellable
import kotlinx.coroutines.CoroutineScope
import kotlinx.coroutines.CoroutineStart
import kotlinx.coroutines.Job
import kotlinx.coroutines.delay
import kotlinx.coroutines.flow.StateFlow
import kotlinx.coroutines.flow.distinctUntilChanged
import kotlinx.coroutines.flow.drop
import kotlinx.coroutines.flow.filterNotNull
import kotlinx.coroutines.launch
import kotlinx.coroutines.sync.Mutex
import kotlinx.coroutines.sync.withLock
import java.util.concurrent.atomic.AtomicBoolean
import java.util.concurrent.atomic.AtomicInteger
import java.util.concurrent.atomic.AtomicReference
import pl.kinowo.data.HiddenFilmsOp
import pl.kinowo.data.SyncPrefs
import pl.kinowo.model.Country

/**
 * Keeps per-device [SyncPrefs] hiddenFilms — and the account's language pick —
 * in step with the server while signed in — the Android counterpart of iOS
 * `StateSyncService`. disabledCinemas is device-local and never touched here.
 *
 * hiddenFilms is per country on both sides (`/api/me/{country}/hidden-films`
 * — a title isn't globally unique across countries the way a cinema display
 * name is), and every read/write here names the country it fetched for, so a
 * reconcile that lands after a country switch can't touch the new country's
 * set. Migration/authority is tracked per country too: the FIRST
 * reconcile for a given country unions local + remote (so nothing set while
 * signed-out, or set for a country never reconciled on this device, is
 * lost), queues a `hide` for each LOCAL-ONLY title on the same edit queue as
 * the user's own edits (there is no bulk write any more), and marks that
 * country migrated once the queue has drained. EVERY reconcile
 * after that treats the SERVER as authoritative for that country — local is
 * replaced with the server's set, so a hide removed elsewhere stays removed
 * instead of being resurrected by a blind union. `reconcile`'s fetch is
 * conditional (stored `ETag`/`Last-Modified` per country), so a reconcile
 * that finds nothing changed costs one round trip with no body.
 *
 * Reconcile runs on login, on app foreground-resume (see
 * [reconcileCurrentCountry], wired from [pl.kinowo.ui.KinowoViewModel.onResume])
 * and implicitly on a country switch (switching country persists a new code
 * and recreates the Activity — see [pl.kinowo.ui.KinowoViewModel.setCountry] —
 * which reconstructs this whole object and reruns [onLogin]/[start] against
 * the new country).
 *
 * Local hide/unhide push IMMEDIATELY now (queued first — see below) — see [hide]/[unhide]/[clear] — no
 * debounce: the old 400 ms debounce existed to batch several toggles into one
 * bulk PUT body, and there is no bulk write left to batch into.
 *
 * A failed pull leaves local prefs authoritative (no overwrite) — exactly the
 * offline behaviour iOS has. Each write is queued (persisted) before it is
 * sent and dequeued once the server accepts it, so one that failed — offline,
 * or the process killed mid-request — is re-sent by the next reconcile
 * (login, resume) before it fetches. One the server refuses for good
 * ([HiddenFilmsWriteRefused]) is dequeued too, as the web drops it: resent,
 * it would only be refused again, and hold back every edit behind it.
 *
 * The language pick rides the LEGACY `/api/me/state` document instead (via
 * [LanguageClient] — there's no granular endpoint for a single scalar), and
 * is NOT gated by the hiddenFilms per-country migration flags — see
 * [reconcileLanguage] for why a scalar pick doesn't need the two-phase dance
 * the sets do. It reconciles at the SAME triggers as hiddenFilms (login,
 * resume, country switch) but as its own independent step, and pushes a
 * local change on its own debounce — see [observeLanguage] — never echoing
 * back a value it just adopted from the server, and never letting the
 * account's older value overwrite a pick it hasn't confirmed yet.
 */
class StateSyncService(
    private val prefs: SyncPrefs,
    private val user: StateFlow<UserProfile?>,
    private val client: HiddenFilmsClient,
    private val languageClient: LanguageClient,
    private val scope: CoroutineScope,
) : StateSync {
    private val loggedIn = AtomicBoolean(false)
    /** Bumped by every genuine logout, which forgets the hiddenFilms queue: a
     *  response from before it must not touch the next session's queue. */
    private val session = AtomicInteger(0)
    private var syncJob: Job? = null
    /** The 400 ms wait before a local pick is sent — only ever the wait: the
     *  send runs outside it, so cancelling a debounce never abandons a push
     *  that may already have reached the server. */
    private var languageDebounceJob: Job? = null
    /** One language push on the wire at a time — see [sendPendingLanguage]. */
    private val languageSendMutex = Mutex()
    /** Counts the language pushes the server confirmed, so a reconcile can
     *  tell that one landed while its fetch was on the wire. */
    private val languagePushesConfirmed = AtomicInteger(0)
    /** Counts local picks, so a send can tell a pick made while it was on the
     *  wire from the one it sent — even when both are the same value. */
    private val languagePicks = AtomicInteger(0)
    /** Serialises every read-modify-write of the persisted hiddenFilms queue. */
    private val queueMutex = Mutex()
    /** Serialises the flushes, so no queued edit is sent twice. Never held
     *  while enqueueing — an edit is persisted even while another is on the wire. */
    private val flushMutex = Mutex()
    /** The language the account is known to hold — last fetched or
     *  successfully pushed; null when unknown (a push failed). A local change
     *  to this value merely adopted the server's pick, so it is never pushed back. */
    private val accountLanguage = AtomicReference<String?>(null)
    /** Whether a language push is on the wire (not merely debouncing). */
    private val languageSendInFlight = AtomicBoolean(false)

    /** Begin observing the auth state. Idempotent enough for a single call
     *  from the composition root. */
    override fun start() {
        scope.launch {
            user.collect { profile -> if (profile != null) onLogin() else onLogout() }
        }
    }

    private suspend fun onLogout() {
        // Clear every country's migration flag only on a GENUINE logout, not
        // the initial null the flow holds before a session restores —
        // otherwise every cold start would re-run the first-login union
        // instead of treating the server as authoritative.
        // The same goes for an unsent language pick: it is persisted
        // precisely so the session restore after a relaunch can still push it.
        // Stop accepting edits BEFORE the clears suspend: one queued behind
        // them would reach the next account.
        if (loggedIn.getAndSet(false)) {
            session.incrementAndGet()
            queueMutex.withLock { prefs.clearHiddenFilmsSyncState() }
            prefs.setPendingLanguagePush(null)
        }
        syncJob?.cancel()
        syncJob = null
        languageDebounceJob?.cancel()
        languageDebounceJob = null
        accountLanguage.set(null)
    }

    private fun onLogin() {
        loggedIn.set(true)
        syncJob?.cancel()
        syncJob = scope.launch {
            // Observe local picks BEFORE the login reconcile (UNDISPATCHED, so
            // it has subscribed by the time the reconcile starts): a pick made
            // while its fetch is in flight must already be pending, or the
            // account's older value would overwrite it. Mirrors iOS.
            launch(start = CoroutineStart.UNDISPATCHED) { observeLanguage() }
            reconcileCurrentCountry() // also reconciles language — see its doc
        }
    }

    /** Reconcile whichever country is currently selected, PLUS language
     *  (which needs no country at all — see [reconcileLanguage]). Called on
     *  login and on app foreground-resume. Public so
     *  [pl.kinowo.ui.KinowoViewModel] can call it from its `onResume()` —
     *  which runs for signed-out users too, so this does nothing without a
     *  session: every request would only draw a 401. */
    override suspend fun reconcileCurrentCountry() {
        if (!loggedIn.get()) return
        reconcileLanguage()
        reconcile(currentCountry())
    }

    /** The country whose deployment the app is browsing — the same resolution
     *  MainActivity applies to pick the API base URL: a never-picked (null)
     *  code is the default country, and a legacy ISO code (`GB`) maps onto the
     *  server's (`uk`). Using the raw pref instead skipped sync entirely for
     *  anyone who picked their city by hand, and keyed legacy installs under a
     *  country code the per-country API doesn't know. */
    private suspend fun currentCountry(): String = Country.byCode(prefs.selectedCountryCode.firstOrNull()).code

    private suspend fun reconcile(country: String) {
        // Unsent local edits first: until the server has them, its set is
        // older than local and must not replace it.
        if (!sendPendingOps(country)) return
        val startedIn = session.get()
        val localBeforeFetch = prefs.hiddenFilmsFor(country)
        // A network error leaves local state authoritative: prefs + flags untouched.
        runCatchingCancellable {
            if (prefs.isHiddenFilmsMigrated(country)) refreshMigrated(country, startedIn, localBeforeFetch)
            else unionFirst(country, startedIn, localBeforeFetch)
        }
    }

    /** An already migrated country: a changed answer REPLACES local; a "not modified" leaves it. */
    private suspend fun refreshMigrated(country: String, startedIn: Int, localBeforeFetch: Set<String>) {
        val answer = client.fetch(country, prefs.hiddenFilmsEtag(country), prefs.hiddenFilmsLastModified(country))
        // Under the lock a logout clears the sync state under, so a
        // logout mid-write cannot land between the check and the writes.
        queueMutex.withLock {
            if (staleAnswer(country, startedIn, localBeforeFetch)) return
            write(country, refreshPlan(answer, prefs.hiddenFilmsFor(country)))
        }
    }

    /** A country's first reconcile: the fetch unioned with local, each local-only title
     *  queued as a hide, and the country migrated once everything owed has landed. */
    private suspend fun unionFirst(country: String, startedIn: Int, localBeforeFetch: Set<String>) {
        val remote = (client.fetch(country, null, null) as? HiddenFilmsFetchResult.Changed)?.state
        // The merge and the hides it owes are written under the lock a
        // logout clears the queue under: a logout while the fetch was out
        // must find nothing re-queued.
        queueMutex.withLock {
            if (staleAnswer(country, startedIn, localBeforeFetch)) return
            write(country, unionPlan(prefs.hiddenFilmsFor(country), remote, prefs.pendingHiddenFilmsOps(country)))
        }
        // Migrated only once everything owed has landed; until then the
        // next reconcile re-sends the queue and runs the union again. And
        // only while the session lasts: a logout cleared the flag for the
        // next account, whose first sign-in owes the union (an empty queue
        // sends nothing, so [sendPendingOps] alone cannot tell).
        if (sendPendingOps(country)) queueMutex.withLock {
            if (!sessionEnded(startedIn)) prefs.setHiddenFilmsMigrated(country, true)
        }
    }

    private suspend fun write(country: String, writes: HiddenFilmsWrites) {
        writes.films?.let { prefs.setHiddenFilms(country, it) }
        writes.queue?.let { prefs.setPendingHiddenFilmsOps(country, it) }
        writes.validators?.let { prefs.setHiddenFilmsValidators(country, it.etag, it.lastModified) }
    }

    /** Whether a fetch's answer is too old to apply: its session ended, or
     *  the user edited the set, while it was on the wire. */
    private suspend fun staleAnswer(country: String, startedIn: Int, localBeforeFetch: Set<String>): Boolean =
        sessionEnded(startedIn) || editedDuringFetch(country, localBeforeFetch)

    /** Whether the session [startedIn] ended since (a logout does not stop
     *  a request in flight). An answer from it is the signed-out account's:
     *  merged in, it would show that account's hides on a signed-out device,
     *  and the hides it queued would go to whoever signs in next. */
    private fun sessionEnded(startedIn: Int): Boolean = session.get() != startedIn || !loggedIn.get()

    /** Whether the user edited [country]'s set while its fetch was on the wire
     *  (the local set moved, or an edit is still queued). The response then
     *  predates that edit, so applying it would drop the edit locally; it is
     *  ignored instead — the edit's own write brings the server level, and
     *  the next reconcile (not yet migrated: the union) runs against both. */
    private suspend fun editedDuringFetch(country: String, localBeforeFetch: Set<String>): Boolean =
        prefs.hiddenFilmsFor(country) != localBeforeFetch || prefs.pendingHiddenFilmsOps(country).isNotEmpty()

    /** Language is a scalar, not a set, so it skips the per-country
     *  migration-flag dance [reconcile] needs entirely — there's no "removed
     *  on another device" case a blind overwrite could wrongly resurrect, so
     *  every reconcile (first or not) settles the same way, as the web does
     *  ([languageSettlement]): the ACCOUNT's explicit pick wins whenever it
     *  has one (restored on login, per spec); otherwise this device's own
     *  explicit pick, if any, becomes the account's. A separate fetch from
     *  [reconcile]'s — [HiddenFilmsClient]'s response never carries
     *  `language` at all, only [LanguageClient]'s does.
     *
     *  The one exception is a PENDING local pick (see
     *  [SyncPrefs.pendingLanguagePush]): it is newer than anything the account
     *  holds, so it is pushed rather than overwritten — whether it was made
     *  just before this reconcile (a pick recreates the activity, whose
     *  onResume reconciles inside the push debounce), while the fetch was in
     *  flight, or its push failed. A network error leaves local state
     *  authoritative: prefs untouched. Mirrors iOS `reconcileLanguage`. */
    private suspend fun reconcileLanguage() {
        if (prefs.pendingLanguagePush() == null) runCatchingCancellable { fetchLanguage() }
        sendPendingLanguage()
    }

    /** The account's pick, settled against this device's — unless a pick
     *  SENT while the fetch was on the wire made its answer stale. */
    private suspend fun fetchLanguage() {
        val confirmedBeforeFetch = languagePushesConfirmed.get()
        val account = languageClient.fetch()
        if (languagePushesConfirmed.get() == confirmedBeforeFetch) settleLanguage(account, UnheldPick.Offer)
    }

    /** Settle the [account]'s pick against this device's: a pick to push is
     *  only marked owed here, and its sender sends it. Either way the account
     *  is known to hold what it answered, so a pick back to it is no change. */
    private suspend fun settleLanguage(account: String?, unheld: UnheldPick) {
        val settlement = languageSettlement(account, prefs.selectedLanguageTag.firstOrNull(), unheld, prefs.pendingLanguagePush())
        when (settlement) {
            is LanguageSettlement.Push -> prefs.setPendingLanguagePush(settlement.language)
            is LanguageSettlement.Adopt -> adopt(settlement.language)
            LanguageSettlement.Keep -> accountLanguage.set(account)
        }
    }

    /** Send the pending pick now, superseding any debounce, ONE push at a
     *  time: a caller arriving while another push is on the wire waits for it,
     *  then sends whatever is pending by then — so two PUTs never race and the
     *  latest pick is the one the account ends on. On success the account
     *  holds the sent value, and a pick made meanwhile is sent next; on a
     *  transient failure the pick stays pending, and the next reconcile
     *  (resume, login) retries it — the same self-heal the hiddenFilms writes
     *  rely on; a permanent refusal ([LanguagePushRefused]) drops it and takes
     *  the account's pick instead. */
    private suspend fun sendPendingLanguage() {
        languageDebounceJob?.cancel()
        languageDebounceJob = null
        languageSendMutex.withLock {
            while (loggedIn.get()) {
                val pending = prefs.pendingLanguagePush() ?: return
                if (pushLanguage(pending) != LanguagePushOutcome.Superseded) return
            }
        }
    }

    /** One PUT of [pending], and what the account then holds. */
    private suspend fun pushLanguage(pending: String): LanguagePushOutcome {
        val picksBeforeSend = languagePicks.get()
        languageSendInFlight.set(true)
        val failure = runCatchingCancellable {
            try { languageClient.push(pending) } finally { languageSendInFlight.set(false) }
        }.exceptionOrNull()
        val newer = if (languagePicks.get() == picksBeforeSend) NewerPick.None else NewerPick.MadeMeanwhile
        val outcome = languagePushOutcome(failure, pending, prefs.pendingLanguagePush(), newer)
        when (outcome) {
            LanguagePushOutcome.Landed -> {
                confirmed(pending)
                prefs.setPendingLanguagePush(null)
            }
            LanguagePushOutcome.Superseded -> confirmed(pending)
            LanguagePushOutcome.Refused -> dropRefusedLanguage()
            // It may or may not have landed: the account's value is unknown
            // until the next fetch, so no pick is a no-op.
            LanguagePushOutcome.Unconfirmed -> accountLanguage.set(null)
        }
        return outcome
    }

    /** The account holds [sent]. */
    private fun confirmed(sent: String) {
        accountLanguage.set(sent)
        languagePushesConfirmed.incrementAndGet()
    }

    /** Refused for good: it can never land, so stop owing it, and take the
     *  account's pick instead — never pushing this one back, nor over a pick
     *  made while that fetch was on the wire. */
    private suspend fun dropRefusedLanguage() {
        accountLanguage.set(null)
        prefs.setPendingLanguagePush(null)
        runCatchingCancellable { settleLanguage(languageClient.fetch(), UnheldPick.Withhold) }
    }

    /** Take the account's pick as this device's. */
    private suspend fun adopt(language: String) {
        accountLanguage.set(language)
        prefs.setLanguageTag(language)
    }

    /** React to every local language change after the login reconcile. A
     *  change to [accountLanguage] merely adopted the server's pick (or went
     *  back to it with no other pick's push on the wire), so it is never
     *  echoed; anything else is a local pick, marked pending and pushed after
     *  a 400 ms debounce so a rapid run of picker taps folds into one PUT.
     *  `distinctUntilChanged` because the
     *  DataStore flow re-emits the same tag on every prefs write (including
     *  the pending-pick write below); `drop(1)` skips the current
     *  (post-reconcile) value. */
    private suspend fun observeLanguage() {
        prefs.selectedLanguageTag
            .distinctUntilChanged()
            .drop(1)
            .filterNotNull()
            .collect { tag -> languagePicked(tag) }
    }

    private suspend fun languagePicked(tag: String) {
        languagePicks.incrementAndGet()
        languageDebounceJob?.cancel()
        languageDebounceJob = null
        val wire = if (languageSendInFlight.get()) PushWire.Busy else PushWire.Idle
        when (localPickRoute(tag, accountLanguage.get(), wire)) {
            LocalPickRoute.AlreadyHeld -> prefs.setPendingLanguagePush(null)
            LocalPickRoute.Owed -> owe(tag)
        }
    }

    /** Mark [tag] pending, and send it once the debounce passes. */
    private suspend fun owe(tag: String) {
        prefs.setPendingLanguagePush(tag)
        languageDebounceJob = scope.launch {
            delay(LANGUAGE_DEBOUNCE_MS)
            scope.launch { sendPendingLanguage() }
        }
    }

    /** Hide one film in [country] — the one the local edit went to: update
     *  local prefs first (the caller's responsibility — see
     *  [pl.kinowo.ui.KinowoViewModel.hide]) then queue and send the write in
     *  the background. The country is the edit's, not whichever is current
     *  when its turn at the queue comes. */
    override fun hide(country: String, title: String) = push(country, HiddenFilmsOp.Hide(title))

    override fun unhide(country: String, title: String) = push(country, HiddenFilmsOp.Unhide(title))

    override fun clear(country: String) = push(country, HiddenFilmsOp.Clear)

    /** Queue [op] (persisted — see [SyncPrefs.pendingHiddenFilmsOps]) and send
     *  the queue. One that fails stays queued; the next reconcile re-sends it
     *  before fetching — unless it was refused for good. */
    private fun push(country: String, op: HiddenFilmsOp) {
        if (!loggedIn.get()) return
        val madeIn = session.get()
        // UNDISPATCHED, so the (fair) queue lock is requested in call order and
        // a hide and the unhide right after it are queued in that order.
        scope.launch(start = CoroutineStart.UNDISPATCHED) {
            queueMutex.withLock {
                // A logout while it waited forgot what the account was owed.
                if (sessionEnded(madeIn)) return@launch
                prefs.setPendingHiddenFilmsOps(country, prefs.pendingHiddenFilmsOps(country) + op)
            }
            sendPendingOps(country)
        }
    }

    /** Send [country]'s queued edits in order, one flush at a time. Returns
     *  whether the queue is now empty. An edit refused for good
     *  ([HiddenFilmsWriteRefused]) is dequeued unsent ([leftTheQueue]); after
     *  each edit leaves the queue its validators are settled by
     *  [validatorsAfterWrite]. Mirrors iOS `sendPendingChanges`. */
    private suspend fun sendPendingOps(country: String): Boolean = flushMutex.withLock {
        val startedIn = session.get()
        var op = prefs.pendingHiddenFilmsOps(country).firstOrNull()
        while (op != null) {
            if (sessionEnded(startedIn)) return@withLock false
            val current: HiddenFilmsOp = op
            val sent = runCatchingCancellable { send(current, country) }
            // A logout while it was on the wire forgot the queue it came from.
            if (sessionEnded(startedIn) || !leftTheQueue(sent.exceptionOrNull())) return@withLock false
            val remaining = queueMutex.withLock {
                prefs.pendingHiddenFilmsOps(country).drop(1).also { prefs.setPendingHiddenFilmsOps(country, it) }
            }
            write(country, HiddenFilmsWrites(validators = validatorsAfterWrite(sent.getOrNull(), remaining, prefs.hiddenFilmsFor(country))))
            op = remaining.firstOrNull()
        }
        true
    }

    private suspend fun send(op: HiddenFilmsOp, country: String): HiddenFilmsState = when (op) {
        is HiddenFilmsOp.Hide -> client.hide(country, op.title)
        is HiddenFilmsOp.Unhide -> client.unhide(country, op.title)
        HiddenFilmsOp.Clear -> client.clear(country)
    }

    private companion object {
        const val LANGUAGE_DEBOUNCE_MS = 400L
    }
}
