import Foundation
#if canImport(KinowoCore)
@testable import KinowoCore
#endif

/// Keeps hiddenFilms — and the account's language pick — in step with the
/// server while signed in.
///
/// `disabledCinemas` never appears here — it's device-local (see
/// `UserPreferences.setDisabledCinemas`) and never has been synced by this
/// class since the cinema-hiding retirement.
///
/// hiddenFilms reconcile happens on THREE triggers: login, app FOREGROUND
/// RESUME (`ContentView.swift`'s `scenePhase == .active`), and a COUNTRY
/// SWITCH (a country this device has never synced needs its own migration,
/// not the previously-selected country's). See `reconcile(country:)`.
///
/// Local hide/unhide/clear-all push IMMEDIATELY (as the prefs'
/// `PreferencesEditListener`), with no debounce: each is its own idempotent
/// request to `HiddenFilmsClient`'s per-title endpoints. Each edit is queued (persisted) before it is sent and dequeued once the
/// server accepts it, so a write that failed — offline, or the app killed
/// mid-request — is re-sent by the next reconcile before it fetches. One the
/// server refuses for good (`HiddenFilmsWriteRefused`) is dequeued too, as the
/// web drops it: resent, it would only be refused again, and hold back every
/// edit behind it.
///
/// The language pick rides the LEGACY `/api/me/state` document instead (via
/// `LanguageClient` — there's no granular endpoint for a single scalar), and
/// is NOT gated by the hiddenFilms per-country migration flags — see
/// `reconcileLanguage` for why a scalar pick doesn't need the two-phase
/// dance the sets do. It reconciles at the SAME triggers as hiddenFilms
/// (login, resume, country switch) but as its own independent step (a
/// separate fetch — `HiddenFilmsClient`'s response never carries `language`
/// at all), and pushes a local change on its OWN debounce (`schedulePush`),
/// never echoing back a value it just adopted from the server.
@MainActor
final class StateSyncService: PreferencesEditListener {
    private let prefs: UserPreferences
    private let client: HiddenFilmsClient
    private let languageClient: LanguageClient
    private var isLoggedIn = false
    /// Bumped by every genuine logout, which forgets the hiddenFilms queue: a
    /// response from before it must not touch the next session's queue.
    private var session = 0
    /// Watches the selected country while signed in.
    private var countryObservation: Task<Void, Never>?
    private var syncTask: Task<Void, Never>?
    /// Holds the language pick's debounced push, if one is waiting.
    private let languagePushDebouncer: Debouncer
    /// The language push on the wire, if any — see `sendPendingLanguage`.
    private var languageSendTask: Task<Void, Never>?
    /// Set while `adopt` writes the account's pick — see there.
    private var adopting = false
    /// Counts the language pushes the server confirmed, so a reconcile can
    /// tell that one landed while its fetch was on the wire.
    private var languagePushesConfirmed = 0
    /// Counts local picks, so a send can tell a pick made while it was on the
    /// wire from the one it sent — even when both are the same value.
    private var languagePicks = 0
    /// The hiddenFilms queue flush in progress, if any — see `sendPendingChanges`.
    private var flushTask: Task<Bool, Never>?
    /// The language the account is known to hold — last fetched or
    /// successfully pushed; nil when unknown (a push failed). A `selectedLanguage` change to this value merely
    /// adopted the server's pick, so it is never pushed back.
    private var accountLanguage: String?
    /// A local pick the server hasn't confirmed yet: its debounced push is
    /// still waiting, or it failed. While set, a reconcile pushes it instead
    /// of fetching — the account's value is by definition OLDER than it.
    /// Persisted in `UserPreferences`, so it outlives a relaunch.
    private var pendingLanguage: String? {
        get { prefs.pendingLanguagePush }
        set { prefs.setPendingLanguagePush(newValue) }
    }

    init(
        prefs: UserPreferences,
        signedInUser: @escaping @MainActor () -> UserProfile?,
        client: HiddenFilmsClient,
        languageClient: LanguageClient,
        languagePushDebouncer: Debouncer = TaskDebouncer()
    ) {
        self.prefs = prefs
        self.client = client
        self.languageClient = languageClient
        self.languagePushDebouncer = languagePushDebouncer
        observeUser(signedInUser)
    }

    /// `signedInUser` reads observable state (`AuthService.user`), watched
    /// here: its current value first — `nil` before a session restores — then
    /// one per change.
    private func observeUser(_ signedInUser: @escaping @MainActor () -> UserProfile?) {
        let users = observedValues(signedInUser)
        // Ends with the service: its next value finds `self` gone.
        Task { [weak self] in
            for await user in users {
                guard let self else { return }
                self.userChanged(to: user)
            }
        }
    }

    private func userChanged(to user: UserProfile?) {
        // `AuthService.user` is re-set to the profile every time
        // `checkSession()` re-runs (the root `.task` restarts when the
        // language `.id` flips) — only the FIRST non-nil value is a login;
        // re-running `onLogin` would start a second country observation
        // and reconcile twice.
        if user == nil { onLogout() } else if !isLoggedIn { onLogin() }
    }

    private func onLogout() {
        // Clear every country's migration flag only on a GENUINE logout,
        // not the initial `nil` before a session restores — otherwise every
        // cold start would re-run the first-login union instead of treating
        // the server as authoritative.
        // The same goes for an unsent language pick: it is persisted
        // precisely so the session restore after a relaunch can still push it.
        if isLoggedIn {
            session += 1
            prefs.clearHiddenFilmsMigration()
            pendingLanguage = nil
        }
        isLoggedIn = false
        cancelSync()
    }

    private func onLogin() {
        isLoggedIn = true
        syncTask = Task { [weak self] in
            guard let self else { return }
            // Observe local edits BEFORE the login reconcile: a pick or hide
            // made while its fetch is in flight must already be pending, or
            // the account's older state would overwrite it. Country switches
            // too: one made meanwhile reconciles its own country.
            self.prefs.editListener = self
            self.observeCountryChanges()
            await self.reconcileLanguage()
            await self.reconcile(country: self.prefs.selectedCountry.code)
        }
    }

    private func cancelSync() {
        syncTask?.cancel()
        syncTask = nil
        languagePushDebouncer.cancel()
        accountLanguage = nil
        if prefs.editListener === self { prefs.editListener = nil }
        countryObservation?.cancel()
        countryObservation = nil
    }

    /// Public entry point for the foreground-resume trigger
    /// (`ContentView.swift`'s `scenePhase` handler) — reconciles whatever
    /// country is currently selected, PLUS language (which needs no country
    /// at all — see `reconcileLanguage`). A no-op while signed out.
    func reconcileCurrentCountry() async {
        guard isLoggedIn else { return }
        await reconcileLanguage()
        await reconcile(country: prefs.selectedCountry.code)
    }

    /// The reconcile for ONE country. The local store keeps one set per
    /// country, exactly like the server, so each country reconciles against
    /// its OWN local bucket — a country switch can neither leak the previous
    /// country's titles into this one nor leave them on screen after a 304,
    /// and a result that lands after the user switched away writes to its own
    /// country's bucket. Already migrated: `refreshMigrated`, a conditional
    /// fetch; else the first reconcile this sign-in, `unionFirst`.
    private func reconcile(country: String) async {
        // Unsent local edits first: until the server has them, its set is
        // older than local and must not replace it.
        guard await sendPendingChanges(country: country) else { return }
        let startedIn = session
        let localBeforeFetch = prefs.hiddenFilms(country: country)
        do {
            let proceed = prefs.isHiddenFilmsMigrated(country: country)
                ? try await refreshMigrated(country: country, startedIn: startedIn, localBeforeFetch: localBeforeFetch)
                : try await unionFirst(country: country, startedIn: startedIn, localBeforeFetch: localBeforeFetch)
            if proceed { prefs.setHiddenFilmsMigrated(country: country) }
        } catch {
            // Local state is authoritative; leave prefs + flags alone, a later
            // reconcile (resume, country switch, next login) retries.
            AppLog.failure("hidden films reconcile", error)
        }
    }

    /// An already migrated country: fetch with the stored validators, and a
    /// fresh result REPLACES local (`refreshPlan`). False when it is stale.
    private func refreshMigrated(country: String, startedIn: Int, localBeforeFetch: Set<String>) async throws -> Bool {
        let (etag, lastModified) = prefs.hiddenFilmsValidators(country: country)
        let answer = try await client.fetch(country: country, etag: etag, lastModified: lastModified)
        guard !staleAnswer(country: country, startedIn: startedIn, localBeforeFetch: localBeforeFetch) else { return false }
        if let writes = refreshPlan(answer) { write(writes, country: country) }
        return true
    }

    /// A country's first reconcile: a fresh 200 unioned with local, every
    /// local-only title queued as a `hide` (`unionPlan`) and sent through the
    /// edit queue, whose rules settle the validators and a hide refused for
    /// good. False when the answer is stale or a send failed.
    private func unionFirst(country: String, startedIn: Int, localBeforeFetch: Set<String>) async throws -> Bool {
        guard case .current(let remote) = try await client.fetch(country: country, etag: nil, lastModified: nil),
              !staleAnswer(country: country, startedIn: startedIn, localBeforeFetch: localBeforeFetch) else { return false }
        let local = prefs.hiddenFilms(country: country)
        let writes = unionPlan(local: local, remote: remote, queued: prefs.pendingHiddenFilmsChanges(country: country))
        write(writes, country: country)
        // Nothing owed: the merged set IS the server's.
        guard writes.queue != nil else { return true }
        return await sendPendingChanges(country: country)
    }

    private func write(_ writes: HiddenFilmsWrites, country: String) {
        prefs.setHiddenFilms(writes.films, country: country)
        if let queue = writes.queue { prefs.setPendingHiddenFilmsChanges(queue, country: country) }
        writeValidators(writes.validators, country: country)
    }

    private func writeValidators(_ validators: HiddenFilmsValidators, country: String) {
        switch validators {
        case .kept(let etag, let lastModified):
            prefs.setHiddenFilmsValidators(country: country, etag: etag, lastModified: lastModified)
        case .dropped:
            prefs.clearHiddenFilmsValidators(country: country)
        }
    }

    /// Whether a fetch's answer is too old to apply: its session ended, or
    /// the user edited the set, while it was on the wire.
    private func staleAnswer(country: String, startedIn: Int, localBeforeFetch: Set<String>) -> Bool {
        sessionEnded(startedIn) || editedDuringFetch(country: country, localBeforeFetch: localBeforeFetch)
    }

    /// Whether the session `startedIn` ended since (a logout does not stop a
    /// request in flight). An answer from it is the signed-out account's:
    /// merged in, it would show that account's hides on a signed-out device,
    /// and the hides it queued would go to whoever signs in next.
    private func sessionEnded(_ startedIn: Int) -> Bool { session != startedIn || !isLoggedIn }

    /// Whether the user edited `country`'s set while its fetch was on the wire
    /// (the local set moved, or an edit is still queued). The response then
    /// predates that edit, so applying it would drop the edit locally; it is
    /// ignored instead — the edit's own write brings the server level, and
    /// the next reconcile (not yet migrated: the union) runs against both.
    private func editedDuringFetch(country: String, localBeforeFetch: Set<String>) -> Bool {
        prefs.hiddenFilms(country: country) != localBeforeFetch || !prefs.pendingHiddenFilmsChanges(country: country).isEmpty
    }

    /// Language is a scalar, not a set, so it skips the per-country
    /// migration-flag dance `reconcile` needs entirely — there's no "removed
    /// on another device" case a blind overwrite could wrongly resurrect, so
    /// every reconcile (first or not) settles the same way, as the web does
    /// (`languageSettlement`): the ACCOUNT's explicit pick wins whenever it
    /// has one (restored on login, per spec); otherwise this device's own
    /// explicit pick, if any, becomes the account's. A separate fetch from
    /// `reconcile`'s — `HiddenFilmsClient`'s response never carries
    /// `language` at all, only `LanguageClient`'s does.
    ///
    /// The one exception is a PENDING local pick (see `pendingLanguage`): it
    /// is newer than anything the account holds, so it is pushed rather than
    /// overwritten — whether it was made just before this reconcile (inside
    /// the push debounce), while the fetch was in flight, or its push failed.
    /// A network error leaves local state authoritative: prefs untouched.
    private func reconcileLanguage() async {
        if pendingLanguage == nil { await AppLog.attempt("language fetch") { try await fetchLanguage() } }
        await sendPendingLanguage()
    }

    /// The account's pick, settled against this device's — unless a pick
    /// SENT while the fetch was on the wire made its answer stale.
    private func fetchLanguage() async throws {
        let confirmedBeforeFetch = languagePushesConfirmed
        let account = try await languageClient.fetch()
        if languagePushesConfirmed == confirmedBeforeFetch { settleLanguage(account, policy: .offerToAccount) }
    }

    /// Settle the `account`'s pick against this device's: a pick to push is
    /// only marked owed here, and its sender sends it. Either way the account
    /// is known to hold what it answered, so a pick back to it is no change.
    private func settleLanguage(_ account: String?, policy: LocalPickPolicy) {
        let settlement = languageSettlement(accountLanguage: account, localLanguage: prefs.explicitLanguage,
                                            policy: policy, pending: pendingLanguage)
        switch settlement {
        case .push(let language): pendingLanguage = language
        case .adopt(let language): adopt(language)
        case .keep: accountLanguage = account
        }
    }

    /// Send the pending pick now, superseding any debounce, ONE push at a
    /// time: a caller arriving while another push is on the wire waits for
    /// it, then sends whatever is still pending — so two PUTs never race and
    /// the latest pick is the one the account ends on. On success the account
    /// holds the sent value, and the same push's loop sends a pick made
    /// meanwhile; on a transient failure the pick stays pending, and a caller
    /// that waited on that push sends it straight away, or else the next
    /// reconcile (resume, country switch, next login) retries it — the same
    /// self-heal the hiddenFilms writes rely on; a permanent refusal
    /// (`LanguagePushRefused`) drops it and takes the account's pick instead.
    private func sendPendingLanguage() async {
        languagePushDebouncer.cancel()
        // Wait out the send on the wire, then send what is still pending: that
        // send's loop picks up a pick made meanwhile only when it succeeds — a
        // failure was the older pick's, not this one's. Android's waiters do the
        // same through `languageSendMutex`.
        while let running = languageSendTask { await running.value }
        guard isLoggedIn, pendingLanguage != nil else { return }
        let task = Task { @MainActor [weak self] in
            while let self, self.isLoggedIn, let pending = self.pendingLanguage {
                guard await self.push(language: pending) == .superseded else { break }
            }
            self?.languageSendTask = nil
        }
        languageSendTask = task
        await task.value
    }

    /// One language PUT, and what the account then holds.
    private func push(language pending: String) async -> LanguagePushOutcome {
        let picksBeforeSend = languagePicks
        let failure: Error?
        do {
            try await languageClient.push(pending)
            failure = nil
        } catch {
            failure = error
        }
        let outcome = languagePushOutcome(failure: failure, sent: pending, pending: pendingLanguage,
                                          meanwhile: languagePicks == picksBeforeSend ? .none : .picked)
        switch outcome {
        case .landed:
            confirmed(pending)
            pendingLanguage = nil
        case .superseded:
            confirmed(pending)
        case .refused:
            await dropRefusedLanguage()
        case .unconfirmed:
            // It may or may not have landed: the account's value is
            // unknown until the next fetch, so no pick is a no-op.
            accountLanguage = nil
        }
        return outcome
    }

    /// The account holds `sent`.
    private func confirmed(_ sent: String) {
        accountLanguage = sent
        languagePushesConfirmed += 1
    }

    /// Refused for good: it can never land, so stop owing it, and take the
    /// account's pick instead — never pushing this one back, nor over a pick
    /// made while that fetch was on the wire.
    private func dropRefusedLanguage() async {
        accountLanguage = nil
        pendingLanguage = nil
        await AppLog.attempt("language fetch") {
            if let account = try await languageClient.fetch() { settleLanguage(account, policy: .adoptOnly) }
        }
    }

    /// Take the account's pick as this device's.
    private func adopt(_ language: String) {
        accountLanguage = language
        // Not a pick: `languageChanged(to:)` hears it synchronously and must not
        // queue it — even from inside a send, where a pick back to the
        // account's value is otherwise kept pending.
        adopting = true
        defer { adopting = false }
        prefs.setLanguage(language)
    }

    /// Push every local hide/unhide/clear-all immediately — see the class doc
    /// for why there's no debounce here any more (language pushes on its own
    /// debounce instead — see `schedulePush`). Heard synchronously: the
    /// selected country read here must still be the one the edit was made in.
    ///
    /// Queue the edit (persisted — see `UserPreferences.pendingHiddenFilmsChanges`)
    /// and send the queue. One that fails stays queued; the next reconcile
    /// re-sends it before fetching — unless it was refused for good.
    func hiddenFilmsEdited(_ change: HiddenFilmsChange) {
        guard isLoggedIn else { return }
        let country = prefs.selectedCountry.code
        prefs.setPendingHiddenFilmsChanges(prefs.pendingHiddenFilmsChanges(country: country) + [change], country: country)
        Task { @MainActor [weak self] in _ = await self?.sendPendingChanges(country: country) }
    }

    /// Send `country`'s queued edits in order, one flush at a time (a flush
    /// already running is awaited first, so none is sent twice). Returns
    /// whether the queue is now empty. An edit refused for good
    /// (`HiddenFilmsWriteRefused`) is dequeued unsent; after each edit leaves
    /// the queue its validators are settled by `validatorsAfterWrite`.
    private func sendPendingChanges(country: String) async -> Bool {
        let previous = flushTask
        let task = Task { @MainActor [weak self] () -> Bool in
            _ = await previous?.value
            guard let self else { return false }
            let startedIn = self.session
            while let change = self.prefs.pendingHiddenFilmsChanges(country: country).first {
                guard !self.sessionEnded(startedIn) else { return false }
                let result: HiddenFilmsResult?
                do { result = try await self.send(change, country: country) } catch {
                    AppLog.failure("hidden films write", error)
                    return false
                }
                // A logout while it was on the wire forgot the queue it came from.
                guard !self.sessionEnded(startedIn) else { return false }
                let remaining = Array(self.prefs.pendingHiddenFilmsChanges(country: country).dropFirst())
                self.prefs.setPendingHiddenFilmsChanges(remaining, country: country)
                self.writeValidators(validatorsAfterWrite(result, remaining: remaining, local: self.prefs.hiddenFilms(country: country)), country: country)
            }
            return true
        }
        flushTask = task
        return await task.value
    }

    /// One queued change on the wire; nil when the server refused it for good.
    private func send(_ change: HiddenFilmsChange, country: String) async throws -> HiddenFilmsResult? {
        do {
            switch change {
            case .hidden(let title):   return try await client.hide(country: country, title: title)
            case .unhidden(let title): return try await client.unhide(country: country, title: title)
            case .clearedAll:          return try await client.clear(country: country)
            }
        } catch is HiddenFilmsWriteRefused {
            return nil
        }
    }

    /// Every language change after launch goes through `setLanguage`: either
    /// an explicit pick, or `reconcileLanguage` adopting `accountLanguage`,
    /// which is skipped. Heard synchronously, so a pick is pending before any
    /// reconcile that follows it can read the account's older value.
    func languageChanged(to language: String) {
        guard !adopting else { return }
        languagePicks += 1
        switch localPickRoute(pick: language, accountLanguage: accountLanguage, wire: languageSendTask == nil ? .idle : .busy) {
        case .alreadyHeld:
            pendingLanguage = nil
            languagePushDebouncer.cancel()
        case .owed:
            pendingLanguage = language
            schedulePush()
        }
    }

    /// Debounced push of `pendingLanguage` — 400ms, long enough that a rapid
    /// run of picker taps folds into one PUT.
    private func schedulePush() {
        languagePushDebouncer.schedule(after: 0.4) { [weak self] in
            Task { @MainActor [weak self] in
                guard let self, self.isLoggedIn else { return }
                await self.sendPendingLanguage()
            }
        }
    }

    /// A country switch reconciles that country the same way login does —
    /// it may be one this device has never synced. No skip for a country
    /// already migrated: `reconcile` is cheap (a conditional GET) once
    /// migrated, so re-running it on every switch back costs nothing.
    private func observeCountryChanges() {
        // The first value is the country selected at login, which the login
        // reconcile already covers.
        let countries = observedValues { [prefs] in prefs.selectedCountry }.dropFirst()
        countryObservation = Task { [weak self] in
            for await country in countries {
                guard let self else { return }
                guard self.isLoggedIn else { continue }
                Task { await self.reconcile(country: country.code) }
            }
        }
    }
}

/// Holds at most one pending action — the language push's debounce: `schedule`
/// replaces whatever is waiting, which then never runs; `cancel` drops it.
/// Injected so a test can fire it without waiting on a clock.
@MainActor
protocol Debouncer: AnyObject {
    func schedule(after delay: TimeInterval, _ action: @escaping @MainActor () -> Void)
    func cancel()
}

/// The production clock: a main-actor task that sleeps out the delay.
@MainActor
final class TaskDebouncer: Debouncer {
    private var pending: Task<Void, Never>?

    func schedule(after delay: TimeInterval, _ action: @escaping @MainActor () -> Void) {
        pending?.cancel()
        pending = Task { @MainActor in
            try? await Task.sleep(for: .seconds(delay))
            guard !Task.isCancelled else { return }
            action()
        }
    }

    func cancel() {
        pending?.cancel()
        pending = nil
    }
}
