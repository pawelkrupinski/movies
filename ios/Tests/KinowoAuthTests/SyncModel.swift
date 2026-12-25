import Foundation
import KinowoTestSupport
@testable import KinowoAuth

// The sync model `StateSyncModelTests` runs: its alphabet (`SyncEvent`), the seeded
// generator and minimiser, and one run of a sequence against the invariants.

/// One step of a generated sequence. Picks are indices resolved against the
/// state when the event runs, so a shrunk sequence stays runnable. A failure
/// prints each step as Swift writes the case (`switchCountry("de")`), ready to
/// paste into a pinned regression test.
enum SyncEvent: Equatable {
    case switchCountry(String), hide, hideRefused, unhide(Int), clear, login, logout, resume
    case remoteHide(String), remoteUnhide(String, Int), networkDown, reconnect
    case pickLanguage(String), remoteLanguage(String)
    /// From now on every response is held on the wire — the server has
    /// applied the request, the device hasn't heard back — so the events after
    /// it interleave with requests in flight.
    case stall
    /// Every held response arrives.
    case release

}

@MainActor
enum SyncModel {
    /// Two countries that share one web origin in production (showtimes.cc).
    static let countries = ["uk", "de"]
    private static let languages = ["en", "de", "pl", "es"]
    private static let length = 30

    /// SplitMix64 — a seeded generator whose sequence is the same on every run.
    struct Random {
        var state: UInt64
        mutating func next(_ bound: Int) -> Int {
            state &+= 0x9E3779B97F4A7C15
            var z = state
            z = (z ^ (z >> 30)) &* 0xBF58476D1CE4E5B9
            z = (z ^ (z >> 27)) &* 0x94D049BB133111EB
            return Int((z ^ (z >> 31)) % UInt64(bound))
        }
    }

    /// What one draw yields, given the drawn country, pick and language.
    private typealias Draw = (_ country: String, _ pick: Int, _ language: String) -> SyncEvent

    /// Each event with its weight out of the 108 a draw falls in: how often a
    /// generated sequence holds it.
    private static let weightedEvents: [(weight: Int, event: Draw)] = [
        (18, { _, _, _ in .hide }),
        (2, { _, _, _ in .hideRefused }),
        (12, { _, pick, _ in .unhide(pick) }),
        (4, { _, _, _ in .clear }),
        (10, { country, _, _ in .switchCountry(country) }),
        (7, { _, _, _ in .login }),
        (5, { _, _, _ in .logout }),
        (8, { _, _, _ in .resume }),
        (5, { country, _, _ in .remoteHide(country) }),
        (3, { country, pick, _ in .remoteUnhide(country, pick) }),
        (7, { _, _, _ in .networkDown }),
        (8, { _, _, _ in .reconnect }),
        (7, { _, _, language in .pickLanguage(language) }),
        (4, { _, _, language in .remoteLanguage(language) }),
        (4, { _, _, _ in .stall }),
        (4, { _, _, _ in .release }),
    ]

    static func generate(seed: UInt64) -> [SyncEvent] {
        var random = Random(state: seed)
        let total = weightedEvents.reduce(0) { $0 + $1.weight }
        return (0..<length).map { _ in
            let country = countries[random.next(countries.count)]
            let pick = random.next(8)
            let language = languages[random.next(languages.count)]
            var drawn = random.next(total)
            for (weight, event) in weightedEvents {
                if drawn < weight { return event(country, pick, language) }
                drawn -= weight
            }
            preconditionFailure("a draw below the weights' total falls in one of them")
        }
    }

    /// Greedily drop events while the sequence still violates the model.
    static func minimise(_ events: [SyncEvent]) async -> [SyncEvent] {
        var current = events
        var shrunk = true
        while shrunk {
            shrunk = false
            for i in current.indices.reversed() {
                var candidate = current
                candidate.remove(at: i)
                if await violation(of: candidate) != nil { current = candidate; shrunk = true; break }
            }
        }
        return current
    }

    /// Run `events` and then settle; the first invariant broken, or nil.
    /// `hangResponses` makes every fake response wait forever, unaccounted for — a
    /// device that never goes quiet, for the test that such a run is a violation.
    static func violation(of events: [SyncEvent], hangResponses: Bool = false,
                          quiesceTurnLimit: Int = 100_000) async -> String? {
        let run = Run(quiesceTurnLimit: quiesceTurnLimit, hangResponses: hangResponses)
        defer { run.tearDown() }
        return await run.play(events)
    }

    @MainActor
    private final class Run {
        private let suite = "StateSyncModel-\(UUID().uuidString)"
        private let defaults: UserDefaults
        private let prefs: UserPreferences
        private let server = FakeHiddenFilmsClient()
        private let languageClient = FakeLanguageClient()
        private let debounce = ManualDebouncer()
        /// Opened at the next `.release`; every response waits on it while set.
        private var stall: AsyncGate?
        /// Responses held by `stall` right now, and how many of them are language calls.
        private var held = 0
        private var languageHeld = 0
        private let account = SignedInAccount()
        private var service: StateSyncService?

        private var signedIn = false
        private var minted = 0
        private var mustHave: [String: Set<String>] = [:]
        private var mustNotHave: [String: Set<String>] = [:]
        private var expectedLanguage: String?

        /// How many scheduler turns `quiesce` may take before the run counts as
        /// never going quiet.
        private let quiesceTurnLimit: Int
        /// Set by the first `quiesce` that hit `quiesceTurnLimit` — a violation
        /// in itself: the invariants mean nothing against a device still busy.
        private var neverQuiet: String?

        /// Set when every response hangs (see `violation(hangResponses:)`); opened at tearDown
        /// so the hung calls finish rather than leak.
        private let hang: AsyncGate?

        init(quiesceTurnLimit: Int, hangResponses: Bool) {
            self.quiesceTurnLimit = quiesceTurnLimit
            hang = hangResponses ? AsyncGate() : nil
            defaults = .scratch(suiteName: suite)
            prefs = UserPreferences(store: defaults)
            prefs.setCountry(Country.all.first { $0.code == SyncModel.countries[0] }!)
            session(signedIn: false)
            server.beforeFetchResponse = { [weak self] in await self?.hold(language: false) }
            server.beforeWriteResponse = { [weak self] in await self?.hold(language: false) }
            languageClient.beforeFetchResponse = { [weak self] in await self?.hold(language: true) }
            languageClient.beforePushResponse = { [weak self] in await self?.hold(language: true) }
        }

        private func hold(language: Bool) async {
            if let hang { await hang.wait() }
            guard let gate = stall else { return }
            held += 1
            if language { languageHeld += 1 }
            await gate.wait()
            held -= 1
            if language { languageHeld -= 1 }
        }

        private func release() async {
            stall?.open()
            stall = nil
        }

        func tearDown() {
            hang?.open()
            defaults.discardScratch(suiteName: suite)
        }

        private var country: String { prefs.selectedCountry.code }

        func play(_ events: [SyncEvent]) async -> String? {
            service = StateSyncService(prefs: prefs, signedInUser: { [account] in account.user },
                                       client: server, languageClient: languageClient, languagePushDebouncer: debounce)
            for (index, event) in events.enumerated() {
                await apply(event)
                await quiesce()
                if let violation = neverQuiet ?? isolationViolation() { return "after event #\(index) \(event): \(violation)" }
            }
            await settle()
            if let neverQuiet { return "while settling: \(neverQuiet)" }
            return isolationViolation() ?? convergenceViolation()
        }

        /// One event of the alphabet: a flat dispatch, each arm its handler.
        private func apply(_ event: SyncEvent) async {
            switch event {
            case .switchCountry(let code): prefs.setCountry(Country.all.first { $0.code == code }!)
            case .hide: hide()
            case .hideRefused: hideRefused()
            case .unhide(let pick): unhide(pick)
            case .clear: clear()
            case .login: login()
            case .logout: logout()
            case .resume: resume()
            case .remoteHide(let c): remoteHide(c)
            case .remoteUnhide(let c, let pick): remoteUnhide(c, pick)
            case .networkDown: network(up: false)
            case .reconnect: network(up: true); resume()
            case .pickLanguage(let language): pickLanguage(language)
            case .remoteLanguage(let language): remoteLanguage(language)
            case .stall: if stall == nil { stall = AsyncGate() }
            case .release: await release()
            }
        }

        private func hide() {
            minted += 1
            let title = "\(country)-\(minted)"
            prefs.hide(title)
            if signedIn { expect(country, title, hidden: true) }
        }

        /// The server never stores it, so it must end up nowhere.
        private func hideRefused() {
            minted += 1
            let title = "\(country)-\(minted)-" + String(repeating: "x", count: FakeHiddenFilmsClient.maxTitleLength)
            prefs.hide(title)
            expect(country, title, hidden: false)
        }

        private func unhide(_ pick: Int) {
            let local = prefs.hiddenFilms(country: country).sorted()
            guard !local.isEmpty else { return }
            let title = local[pick % local.count]
            prefs.unhide(title)
            if signedIn { expect(country, title, hidden: false) }
        }

        private func clear() {
            let local = prefs.hiddenFilms(country: country)
            prefs.unhideAll()
            if signedIn {
                mustNotHave[country, default: []].formUnion(local.union(mustHave[country] ?? []))
                mustHave[country] = []
            }
        }

        private func login() {
            session(signedIn: true)
            account.user = UserProfile(displayName: "Model", email: "model@example.com", avatarUrl: nil, provider: "google")
            signedIn = true
        }

        /// What the account is still owed is forgotten with the session.
        private func logout() {
            if signedIn { forgetWhatTheSessionOwes() }
            session(signedIn: false)
            account.user = nil
            signedIn = false
        }

        private func forgetWhatTheSessionOwes() {
            for c in SyncModel.countries {
                for change in prefs.pendingHiddenFilmsChanges(country: c) {
                    switch change {
                    case .hidden(let t), .unhidden(let t): unconstrain(c, t)
                    case .clearedAll: mustHave[c] = []; mustNotHave[c] = []
                    }
                }
            }
            if prefs.pendingLanguagePush != nil { expectedLanguage = nil }
        }

        private func remoteHide(_ c: String) {
            minted += 1
            let title = "\(c)-r\(minted)"
            server.remote[c, default: []].insert(title)
            // A clear this device still owes the account lands after it.
            if !prefs.pendingHiddenFilmsChanges(country: c).contains(.clearedAll) { expect(c, title, hidden: true) }
        }

        private func remoteUnhide(_ c: String, _ pick: Int) {
            let remote = (server.remote[c] ?? []).sorted()
            guard !remote.isEmpty else { return }
            let title = remote[pick % remote.count]
            server.remote[c]?.remove(title)
            // A first sync's union may legitimately bring it back.
            unconstrain(c, title)
        }

        private func pickLanguage(_ language: String) {
            // Picking the language already on screen changes nothing.
            guard prefs.selectedLanguage != language else { return }
            prefs.setLanguage(language)
            // Signed out, the account's own pick wins at the next login.
            expectedLanguage = signedIn ? language : nil
        }

        private func remoteLanguage(_ language: String) {
            languageClient.remote = language
            // A pick this device still owes the account is newer; and one
            // this device's request already on the wire races — last
            // writer wins, there is no conditional PUT.
            expectedLanguage = prefs.pendingLanguagePush != nil || languageHeld > 0 ? nil : language
        }

        /// Let every Task, main-queue hop and in-flight fake call the event
        /// started run out, firing the language debounce whenever one is
        /// armed. No wall clock: everything here runs on the main actor, whose
        /// queue is FIFO, so yielding until nothing is in flight for a good
        /// run of turns is both deterministic and fast.
        private func quiesce() async {
            var idleTurns = 0
            var turns = 0
            while idleTurns < 20, turns < quiesceTurnLimit {
                turns += 1
                await Task.yield()
                if debounce.hasPending {
                    debounce.fire()
                    idleTurns = 0
                } else {
                    idleTurns = server.inFlight + languageClient.inFlight == held ? idleTurns + 1 : 0
                }
            }
            if idleTurns < 20, neverQuiet == nil {
                neverQuiet = "never went quiet within \(quiesceTurnLimit) turns (debounce pending: " +
                    "\(debounce.hasPending), in flight: \(server.inFlight + languageClient.inFlight), held: \(held))"
            }
        }

        /// A foreground reconcile, not awaited: under a stall it waits on held
        /// responses, and the events after it must still run (`quiesce`
        /// waits for whatever it can finish).
        private func resume() {
            Task { [service] in await service?.reconcileCurrentCountry() }
        }

        /// What the server makes of this device's session cookie.
        private func session(signedIn: Bool) {
            server.signedIn = signedIn
            languageClient.signedIn = signedIn
        }

        private func network(up: Bool) {
            server.shouldFailFetch = !up
            server.shouldFailWrite = !up
            languageClient.shouldFailFetch = !up
            languageClient.shouldFailPush = !up
        }

        private func expect(_ c: String, _ title: String, hidden: Bool) {
            if hidden { mustHave[c, default: []].insert(title); mustNotHave[c]?.remove(title) }
            else { mustNotHave[c, default: []].insert(title); mustHave[c]?.remove(title) }
        }

        private func unconstrain(_ c: String, _ title: String) {
            mustHave[c]?.remove(title)
            mustNotHave[c]?.remove(title)
        }

        /// Network up, signed in, every country reconciled — twice, so a first
        /// sync's union pushes have landed before anything is compared.
        private func settle() async {
            await release()
            network(up: true)
            if !signedIn { await apply(.login) }
            await quiesce()
            for _ in 0..<2 {
                for c in SyncModel.countries {
                    await apply(.switchCountry(c))
                    await quiesce()
                    await apply(.resume)
                    await quiesce()
                }
            }
        }

        private func isolationViolation() -> String? {
            for c in SyncModel.countries {
                let foreignRemote = (server.remote[c] ?? []).filter { !$0.hasPrefix("\(c)-") }
                if !foreignRemote.isEmpty { return "server bucket '\(c)' holds another country's titles \(foreignRemote.sorted())" }
                let foreignLocal = prefs.hiddenFilms(country: c).filter { !$0.hasPrefix("\(c)-") }
                if !foreignLocal.isEmpty { return "local list '\(c)' holds another country's titles \(foreignLocal.sorted())" }
            }
            return nil
        }

        private func convergenceViolation() -> String? {
            for c in SyncModel.countries {
                let local = prefs.hiddenFilms(country: c)
                let remote = server.remote[c] ?? []
                if local != remote { return "after settling, '\(c)' local \(local.sorted()) != server \(remote.sorted())" }
                let lost = (mustHave[c] ?? []).subtracting(remote)
                if !lost.isEmpty { return "after settling, '\(c)' lost hides \(lost.sorted()) (server \(remote.sorted()))" }
                let resurrected = (mustNotHave[c] ?? []).intersection(remote)
                if !resurrected.isEmpty { return "after settling, '\(c)' resurrected unhidden \(resurrected.sorted())" }
            }
            if let remote = languageClient.remote, prefs.selectedLanguage != remote {
                return "after settling, local language \(prefs.selectedLanguage) != account's \(remote)"
            }
            if let expectedLanguage, languageClient.remote != expectedLanguage {
                return "after settling, the account's language is \(languageClient.remote ?? "nil"), expected the last pick \(expectedLanguage)"
            }
            return nil
        }
    }
}
