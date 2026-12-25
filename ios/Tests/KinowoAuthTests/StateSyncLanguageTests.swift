import XCTest
@testable import KinowoAuth

/// `StateSyncService`'s language sync: the account's pick adopted, a local pick pushed,
/// failed and refused pushes, and picks racing requests on the wire.
final class StateSyncLanguageTests: StateSyncServiceTestCase {

    // MARK: - Language sync — a scalar, so no migration-flag dance, and its
    // own fetch/push via LanguageClient (HiddenFilmsClient's response never
    // carries it)

    /// The account's pick is restored regardless of the per-country
    /// migration flags — this is the very first merge (flags unset), which
    /// the sets' union path shares, but language must not wait for a second
    /// login.
    func testLoginRestoresAccountLanguage() async throws {
        languageClient.remote = "de"
        let sync = makeSyncService()
        login()

        await waitUntil { self.prefs.selectedLanguage == "de" }
        _ = sync
    }

    /// The account has no pick yet, but this device does (set before login,
    /// e.g. while anonymous) — it gets adopted as the account's, same
    /// "migrate this device's local state up" spirit as the sets.
    func testLoginPushesLocalExplicitLanguageWhenAccountHasNone() async throws {
        prefs.setLanguage("es")
        languageClient.remote = nil
        let sync = makeSyncService()

        login()
        await waitUntil { self.languageClient.pushes == ["es"] }
        _ = sync
    }

    /// Neither side has an explicit pick — nothing to restore or stamp onto
    /// the account, and no push at all: unlike the sets, language reconcile
    /// makes no fixed first write. `selectedLanguage` stays on whatever
    /// `resolve()` fell back to at init (device/storefront/English).
    func testLoginLeavesResolvedDefaultAloneWhenNeitherSideHasAPick() async throws {
        let resolvedAtInit = prefs.selectedLanguage
        languageClient.remote = nil
        let sync = makeSyncService()

        login()
        await loginSettled(language: resolvedAtInit)
        XCTAssertFalse(debounce.hasPending)

        XCTAssertEqual(prefs.selectedLanguage, resolvedAtInit)
        XCTAssertNil(languageClient.lastPushed)
        _ = sync
    }

    /// A pick made AFTER login (not just the merge-on-login case above)
    /// reaches the server too, through language's own debounced push.
    func testLanguagePickAfterLoginIsPushed() async throws {
        languageClient.remote = nil
        let sync = makeSyncService()
        login()
        // Neither side has a pick, so this merge pushes nothing — no
        // expectation to await; wait for it to settle so the observer the
        // pick below needs is live.
        await loginSettled(language: prefs.selectedLanguage)

        prefs.setLanguage("de")
        debounce.fire()
        await waitUntil { self.languageClient.pushes == ["de"] }
        _ = sync
    }

    /// A foreground reconcile inside the push debounce used to fetch the
    /// account's OLDER pick, write it over the one just made, and push that
    /// old value back — cancelling the push of the new one. The pending pick
    /// must win and reach the server instead.
    func testReconcileRightAfterAPickKeepsThePickAndPushesIt() async throws {
        languageClient.remote = "de"
        let sync = makeSyncService()
        login()
        await loginSettled(language: "de")

        prefs.setLanguage("es")
        await Task.yield()
        await sync.reconcileCurrentCountry()

        XCTAssertEqual(prefs.selectedLanguage, "es")
        await waitUntil { self.languageClient.remote == "es" }
        // The debounce runs out after the reconcile already sent the pick:
        // it must find nothing left to send.
        debounce.fire()
        await Task.yield()
        XCTAssertEqual(languageClient.pushes, ["es"])
        _ = sync
    }

    /// Adopting the account's pick on a resume reconcile (another device
    /// changed it) is not a local pick: it must not echo the same value
    /// straight back to the server.
    func testAdoptingTheAccountLanguageDoesNotPushItBack() async throws {
        languageClient.remote = "de"
        let sync = makeSyncService()
        login()
        await loginSettled(language: "de")

        languageClient.remote = "pl"
        await sync.reconcileCurrentCountry()
        XCTAssertEqual(prefs.selectedLanguage, "pl")

        // Whatever debounce the adoption left armed runs out: still no push.
        XCTAssertFalse(debounce.hasPending)
        debounce.fire()
        await Task.yield()
        XCTAssertEqual(languageClient.pushes, [])
        _ = sync
    }

    /// A push the server rejected is still pending: the next reconcile
    /// retries it rather than adopting the account's older value.
    func testAFailedLanguagePushIsRetriedOnTheNextReconcile() async throws {
        languageClient.remote = "de"
        let sync = makeSyncService()
        login()
        await loginSettled(language: "de")

        await pickWhosePushFails("es")

        await sync.reconcileCurrentCountry()

        XCTAssertEqual(prefs.selectedLanguage, "es")
        XCTAssertEqual(languageClient.remote, "es")
        _ = sync
    }

    /// A push the server refuses for good (a language this server does not
    /// know) can never land: kept pending, it was re-pushed on every reconcile
    /// and the account's own pick never came back. It is dropped, and the
    /// account's pick adopted, without pushing the refused one again.
    func testALanguagePushRefusedForGoodIsDroppedForTheAccountsPick() async throws {
        languageClient.remote = "de"
        let sync = makeSyncService()
        login()
        await loginSettled(language: "de")

        languageClient.refusePush = true
        let attemptsBefore = languageClient.pushesStarted
        prefs.setLanguage("es")
        debounce.fire()
        await waitUntil { self.languageClient.pushesStarted > attemptsBefore && self.languageClient.inFlight == 0 }

        await waitUntil { self.prefs.selectedLanguage == "de" }
        let attempts = languageClient.pushesStarted
        await sync.reconcileCurrentCountry()
        XCTAssertEqual(prefs.selectedLanguage, "de")
        XCTAssertEqual(languageClient.pushesStarted, attempts, "the refused pick must not be pushed again")
        _ = sync
    }

    /// After a refusal the account's pick is fetched to take its place — but a
    /// pick the user makes while that fetch is on the wire is newer than its
    /// answer. Adopting it anyway reverted the screen to the account's
    /// language while the new pick was still pushed, leaving the device and
    /// the account on different languages.
    func testAPickMadeWhileARefusedPushFetchesTheAccountsPickIsKept() async throws {
        languageClient.remote = "de"
        let sync = makeSyncService()
        login()
        await loginSettled(language: "de")

        languageClient.refusePush = true
        let gate = AsyncGate()
        languageClient.onPush = { [languageClient] _ in
            languageClient!.refusePush = false
            languageClient!.beforeFetch = { await gate.wait() }
        }
        let fetchesBefore = languageClient.fetchesStarted
        prefs.setLanguage("es")
        debounce.fire()
        await waitUntil { self.languageClient.fetchesStarted > fetchesBefore } // refused, fetching
        prefs.setLanguage("fr")
        gate.open()
        debounce.fire()

        await waitUntil { self.languageClient.remote == "fr" && self.languageClient.inFlight == 0 }
        XCTAssertEqual(prefs.selectedLanguage, "fr")
        _ = sync
    }

    /// A pick whose push failed survives a relaunch: the next session's
    /// login reconcile pushes it instead of restoring the account's older
    /// value over it.
    func testAFailedLanguagePushSurvivesARelaunch() async throws {
        languageClient.remote = "de"
        let sync1 = makeSyncService()
        login()
        await loginSettled(language: "de")

        await pickWhosePushFails("es")

        // Relaunch: fresh prefs over the same store, fresh service, session restored.
        prefs = UserPreferences(store: defaults)
        let account2 = SignedInAccount()
        let sync2 = StateSyncService(prefs: prefs, signedInUser: { account2.user }, client: client, languageClient: languageClient)
        account2.signIn()
        await waitUntil { self.languageClient.remote == "es" }
        XCTAssertEqual(prefs.selectedLanguage, "es")
        _ = (sync1, sync2)
    }

    /// Picking back to the account's language while another pick's push is
    /// still in flight: the pick-back matches what the account held when it
    /// was made, so nothing was sent for it, and the in-flight push then
    /// left the server on the abandoned pick. The final pick must win.
    func testPickingBackWhileAPushIsInFlightEndsOnTheFinalPick() async throws {
        languageClient.remote = "de"
        let sync = makeSyncService()
        login()
        await loginSettled(language: "de")

        let gate = AsyncGate()
        languageClient.beforePush = { await gate.wait() }
        prefs.setLanguage("es")
        debounce.fire()
        await waitUntil { self.languageClient.pushesStarted == 1 }
        prefs.setLanguage("de")
        languageClient.beforePush = nil
        gate.open()
        debounce.fire()

        await waitUntil { self.languageClient.pushes.last == "de" }
        XCTAssertEqual(languageClient.remote, "de")
        _ = sync
    }

    /// Picking back while another pick's push is in flight, when that push
    /// then fails AFTER the server applied it: the account now holds the
    /// abandoned pick, so the pick-back must stay pending and win the next
    /// reconcile rather than the account's value being adopted. Mirrors Android.
    func testAPickBackSurvivesAnInFlightPushThatFailsAfterLanding() async throws {
        languageClient.remote = "de"
        let sync = makeSyncService()
        login()
        await loginSettled(language: "de")

        let gate = AsyncGate()
        languageClient.beforePushResponse = { await gate.wait(); throw URLError(.networkConnectionLost) }
        prefs.setLanguage("es")
        debounce.fire()
        await waitUntil { self.languageClient.pushesStarted == 1 }
        prefs.setLanguage("de")
        gate.open()
        await waitUntil { self.languageClient.inFlight == 0 }
        languageClient.beforePushResponse = nil
        XCTAssertEqual(languageClient.remote, "es") // the lost push landed

        await sync.reconcileCurrentCountry()

        XCTAssertEqual(prefs.selectedLanguage, "de")
        XCTAssertEqual(languageClient.remote, "de")
    }

    /// A pick made while another pick's push is still on the wire waits for
    /// it: two PUTs in flight at once could land in either order, leaving the
    /// account on the older pick. One push at a time; the latest pick wins.
    func testLanguagePushesAreSentOneAtATimeAndTheLatestWins() async throws {
        languageClient.remote = "de"
        let sync = makeSyncService()
        login()
        await loginSettled(language: "de")

        let gate = AsyncGate()
        languageClient.beforePushResponse = { await gate.wait() }
        prefs.setLanguage("es")
        debounce.fire()
        await waitUntil { self.languageClient.pushesStarted == 1 }
        prefs.setLanguage("fr")
        debounce.fire() // past the debounce, with the first push still on the wire
        await Task.yield()
        XCTAssertEqual(languageClient.pushesStarted, 1)
        gate.open()

        await waitUntil { self.languageClient.remote == "fr" && self.languageClient.inFlight == 0 }
        XCTAssertEqual(languageClient.maxPushesInFlight, 1)
        XCTAssertEqual(languageClient.pushes, ["es", "fr"])
        _ = sync
    }

    /// A pick whose debounce fires while an earlier pick's push is on the
    /// wire waits for that push — and must still be sent when that push
    /// FAILS: the failure was the older pick's, not this one's. It used to
    /// wait on the failed send and then give up, leaving the newer pick
    /// unsent until the next reconcile. Mirrors Android, whose waiter takes
    /// the send lock after the failure and sends it.
    func testAPickWaitingOnAFailedPushIsSentAfterIt() async throws {
        languageClient.remote = "de"
        let sync = makeSyncService()
        login()
        await waitUntil { self.prefs.selectedLanguage == "de" && self.languageClient.inFlight == 0 }

        // Only the held push fails: it arms the failure once released, and
        // disarms it as it answers.
        let gate = AsyncGate()
        languageClient.beforePush = { await gate.wait(); self.languageClient.shouldFailPush = true }
        languageClient.onPush = { _ in self.languageClient.shouldFailPush = false }
        prefs.setLanguage("es")
        debounce.fire()
        await waitUntil { self.languageClient.pushesStarted == 1 }
        languageClient.beforePush = nil
        prefs.setLanguage("fr")
        debounce.fire()
        await Task.yield()
        gate.open()

        await waitUntil { self.languageClient.pushes == ["fr"] && self.languageClient.inFlight == 0 }
        XCTAssertEqual(languageClient.remote, "fr")
        _ = sync
    }

    /// A pick made AND sent while a reconcile's fetch is on the wire: the
    /// fetch's answer predates it, so adopting that answer would put the
    /// account's older pick back over the one it just confirmed. Mirrors Android.
    func testAPickSentDuringAReconcileFetchSurvivesItsAnswer() async throws {
        languageClient.remote = "de"
        let sync = makeSyncService()
        login()
        await waitUntil { self.prefs.selectedLanguage == "de" && self.languageClient.inFlight == 0 }

        let gate = AsyncGate()
        languageClient.beforeFetchResponse = { await gate.wait() }
        let reconcile = Task { await sync.reconcileCurrentCountry() }
        await waitUntil { self.languageClient.fetchesStarted == 2 && self.languageClient.inFlight == 1 }
        prefs.setLanguage("es")
        debounce.fire()
        await waitUntil { self.languageClient.pushes == ["es"] }
        gate.open()
        await reconcile.value

        XCTAssertEqual(prefs.selectedLanguage, "es")
        XCTAssertEqual(languageClient.remote, "es")
    }

    /// Picking pl, then es, then pl again while the first pl is on the wire,
    /// with another device picking en in between: the final pl is a NEW pick,
    /// newer than en, even though it equals the value just confirmed — it
    /// must be sent, not taken as already done. Mirrors Android.
    func testARepeatedPickMadeWhileItsTwinIsOnTheWireIsSentAgain() async throws {
        languageClient.remote = "de"
        let sync = makeSyncService()
        login()
        await waitUntil { self.prefs.selectedLanguage == "de" && self.languageClient.inFlight == 0 }

        let gate = AsyncGate()
        languageClient.beforePushResponse = { await gate.wait() }
        prefs.setLanguage("pl")
        debounce.fire()
        await waitUntil { self.languageClient.remote == "pl" } // applied, its response on the wire
        languageClient.beforePushResponse = nil
        prefs.setLanguage("es")
        languageClient.remote = "en" // another device
        prefs.setLanguage("pl")
        debounce.fire()
        gate.open()

        await waitUntil { self.languageClient.inFlight == 0 && self.languageClient.pushesStarted >= 2 }
        XCTAssertEqual(languageClient.remote, "pl")
        _ = sync
    }

    /// A pick made while the LOGIN reconcile's fetch is in flight: the
    /// observers used to start only after that reconcile, so the pick was
    /// never marked pending and the account's older value overwrote it.
    func testAPickDuringTheLoginFetchIsKeptAndPushed() async throws {
        languageClient.remote = "de"
        let gate = AsyncGate()
        languageClient.beforeFetch = { await gate.wait() }
        let sync = makeSyncService()
        login()
        await waitUntil { self.languageClient.fetchesStarted == 1 }

        prefs.setLanguage("es")
        debounce.fire()
        languageClient.beforeFetch = nil
        gate.open()

        await waitUntil { self.languageClient.remote == "es" }
        XCTAssertEqual(prefs.selectedLanguage, "es")
        _ = sync
    }

    /// A genuine logout forgets the unsent pick — the next sign-in may be a
    /// different account, which must not inherit it.
    func testLogoutForgetsAnUnsentLanguagePick() async throws {
        languageClient.remote = "de"
        let sync = makeSyncService()
        login()
        await loginSettled(language: "de")
        languageClient.shouldFailPush = true
        prefs.setLanguage("es")
        XCTAssertEqual(prefs.pendingLanguagePush, "es")

        account.user = nil
        await waitUntil { self.prefs.pendingLanguagePush == nil }
        _ = sync
    }

    /// Pick `language` while the server fails every push: its push is tried
    /// once, fails, and nothing is left on the wire; pushes succeed again after.
    private func pickWhosePushFails(_ language: String) async {
        languageClient.shouldFailPush = true
        let attemptsBefore = languageClient.pushesStarted
        prefs.setLanguage(language)
        debounce.fire()
        await waitUntil { self.languageClient.pushesStarted > attemptsBefore && self.languageClient.inFlight == 0 }
        languageClient.shouldFailPush = false
    }
}
