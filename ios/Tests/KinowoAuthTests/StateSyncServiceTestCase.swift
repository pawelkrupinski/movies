import XCTest
import KinowoTestSupport
@testable import KinowoAuth

/// What every `StateSyncService` test class shares: the preferences over the scratch defaults, the
/// fake clients, the signed-in account, the hand-fired language debounce, and the
/// main-queue waits. The tests themselves are split by concern: first sync
/// (`StateSyncFirstSyncTests`), language (`StateSyncLanguageTests`), hidden-film
/// writes (`StateSyncWriteTests`) and country switch (`StateSyncCountrySwitchTests`).
@MainActor
class StateSyncServiceTestCase: ScratchDefaultsTestCase {

    var prefs: UserPreferences!
    var client: FakeHiddenFilmsClient!
    var languageClient: FakeLanguageClient!
    var account: SignedInAccount!

    override func setUp() async throws {
        try await super.setUp()
        prefs = UserPreferences(store: defaults)
        client = FakeHiddenFilmsClient()
        languageClient = FakeLanguageClient()
        account = SignedInAccount()
    }

    /// The language push's debounce, advanced by hand (`debounce.fire()`),
    /// so a pick's push costs no 400 ms wait. The production clock has its own
    /// tests (`TaskDebouncerTests`).
    let debounce = ManualDebouncer()

    func makeSyncService() -> StateSyncService {
        StateSyncService(
            prefs: prefs,
            signedInUser: { [account] in account!.user },
            client: client,
            languageClient: languageClient,
            languagePushDebouncer: debounce
        )
    }

    /// Take main-queue turns until `cond` holds. No wall clock: the service,
    /// its fakes and `AsyncGate` all run on the main queue, so a state the
    /// code under test reaches, it reaches within a bounded number of turns
    /// however loaded the machine is — a wall-clock budget is spent by a
    /// process merely waiting for a core.
    func waitUntil(turns: Int = 1_000, _ cond: () -> Bool,
                           file: StaticString = #filePath, line: UInt = #line) async {
        for _ in 0..<turns {
            if cond() { return }
            await nextMainQueueTurn()
        }
        if !cond() { XCTFail("condition not met within \(turns) main-queue turns", file: file, line: line) }
    }

    /// One turn of the main queue: resumes behind every block already queued
    /// on it. Not `Task.yield()` — that lets main-actor jobs run but can come
    /// back before a `DispatchQueue.main` block gets its turn.
    func nextMainQueueTurn() async {
        await withCheckedContinuation { continuation in DispatchQueue.main.async { continuation.resume() } }
    }

    /// Let whatever the last step set off run out — for an assertion that
    /// something did NOT happen. A (wrongly) triggered request is a few
    /// main-queue turns away, well inside these.
    /// Let a change to observed state (the signed-in user, the selected
    /// country) reach the service: its observation takes a few main-actor hops.
    func letTheServiceHear() async {
        for _ in 0..<5 { await nextMainQueueTurn() }
    }

    func settle() async {
        for _ in 0..<50 { await nextMainQueueTurn() }
    }

    /// The login reconcile has finished — language adopted, the country's
    /// set migrated, nothing on the wire — so the change observers are live.
    func loginSettled(language: String) async {
        await waitUntil {
            self.prefs.selectedLanguage == language && self.languageClient.inFlight == 0
                && self.prefs.isHiddenFilmsMigrated(country: self.pl)
        }
    }

    func login() {
        account.signIn()
    }

    let pl = "pl"
    let unitedKingdom = Country.all.first { $0.code == "uk" }!
}
