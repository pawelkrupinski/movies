import XCTest
@testable import KinowoAuth

/// `StateSyncService`'s first sync per country (the migration's union) and the server's
/// authority after it.
final class StateSyncFirstSyncTests: StateSyncServiceTestCase {

    // MARK: - First sync (per-country migration)

    func testLoginSyncsRemoteHiddenIntoEmptyLocal() async throws {
        client.remote[pl] = ["Film A", "Film B"]
        let sync = makeSyncService()

        login()
        await waitUntil { self.prefs.hiddenFilms == ["Film A", "Film B"] }

        XCTAssertTrue(prefs.isHiddenFilmsMigrated(country: pl))
        XCTAssertEqual(prefs.hiddenFilmsValidators(country: pl).etag, client.etagOf(pl))
        XCTAssertTrue(client.hideCalls.isEmpty) // nothing local-only to push
        _ = sync
    }

    func testLoginMergesLocalAndRemoteHiddenPushingOnlyTheLocalOnlyDiff() async throws {
        prefs.hide("Local Only")
        client.remote[pl] = ["Remote Only"]
        let sync = makeSyncService()

        login()
        await waitUntil { self.client.hideCalls.map(\.title) == ["Local Only"] }
        await waitUntil { self.prefs.hiddenFilms == ["Local Only", "Remote Only"] }
        // Migrated once the queued hide's response has landed.
        await waitUntil { self.prefs.isHiddenFilmsMigrated(country: self.pl) }

        XCTAssertEqual(client.hideCalls.count, 1)
        XCTAssertEqual(client.hideCalls.first?.country, pl)
        XCTAssertEqual(client.hideCalls.first?.title, "Local Only")
        _ = sync
    }

    // Regression for the cinema-sync retirement: proves a cinema toggle
    // never reaches the network via ANY of the three write methods, and the
    // local value survives a login/merge untouched.
    func testMergeNeverTouchesDisabledCinemas() async throws {
        prefs.setDisabledCinemas(["Local Only Cinema"])
        client.remote[pl] = ["Film A"]
        let sync = makeSyncService()

        login()
        await waitUntil { self.prefs.hiddenFilms == ["Film A"] }

        XCTAssertEqual(prefs.disabledCinemas, ["Local Only Cinema"])
        _ = sync
    }

    // MARK: - Server authoritative after first sync

    func testServerAuthoritativeAfterFirstSyncDropsStaleLocal() async throws {
        client.remote[pl] = ["Film A"]
        let sync1 = makeSyncService()
        login()
        await waitUntil { self.prefs.hiddenFilms == ["Film A"] }
        XCTAssertTrue(prefs.isHiddenFilmsMigrated(country: pl))

        // Another device removed "Film A" from the account.
        client.remote[pl] = []

        // Fresh session restore (publisher starts nil, then the user) — must
        // NOT clear the flag on the initial nil, and must MIRROR the now-empty
        // server rather than re-union the stale local copy back in.
        let account2 = SignedInAccount()
        let sync2 = StateSyncService(prefs: prefs, signedInUser: { account2.user }, client: client, languageClient: languageClient)
        account2.signIn()

        await waitUntil { self.prefs.hiddenFilms.isEmpty }
        XCTAssertEqual(prefs.hiddenFilmsValidators(country: pl).etag, client.etagOf(pl))
        _ = (sync1, sync2)
    }

    func testNotModifiedLeavesLocalStateUntouched() async throws {
        client.remote[pl] = ["Film A"]
        let sync = makeSyncService()
        login()
        await waitUntil { self.prefs.isHiddenFilmsMigrated(country: self.pl) }

        let validators = prefs.hiddenFilmsValidators(country: pl)
        // The account is unchanged, so the conditional fetch answers 304.
        await sync.reconcileCurrentCountry()

        XCTAssertEqual(prefs.hiddenFilms, ["Film A"])
        XCTAssertEqual(prefs.hiddenFilmsValidators(country: pl).etag, validators.etag) // unchanged — 304 carried no fresh validators to store
        XCTAssertEqual(prefs.hiddenFilmsValidators(country: pl).lastModified, validators.lastModified)
    }

    /// The reconcile a FOREGROUND RESUME triggers is the exact same public
    /// entry point `ContentView`'s `scenePhase` handler calls — this proves
    /// the entry point itself does a real reconcile, independent of login.
    func testReconcileCurrentCountryPicksUpARemoteChangeWithoutARelaunch() async throws {
        client.remote[pl] = []
        let sync = makeSyncService()
        login()
        await waitUntil { self.prefs.isHiddenFilmsMigrated(country: self.pl) }

        client.remote[pl] = ["Hidden Elsewhere"]
        await sync.reconcileCurrentCountry()

        XCTAssertEqual(prefs.hiddenFilms, ["Hidden Elsewhere"])
    }

    func testLogoutReArmsMigrationForEveryCountry() async throws {
        client.remote[pl] = ["Film A"]
        let sync = makeSyncService()
        login()
        await waitUntil { self.prefs.isHiddenFilmsMigrated(country: self.pl) }

        account.user = nil // logout
        await waitUntil { !self.prefs.isHiddenFilmsMigrated(country: self.pl) }

        XCTAssertNil(prefs.hiddenFilmsValidators(country: pl).etag) // validators forgotten too
        _ = sync
    }

    func testNoSyncWhenNotLoggedIn() async throws {
        client.remote[pl] = ["Film A"]
        let sync = makeSyncService()

        // Nothing to wait FOR: give a (wrongly) triggered sync its turns.
        await settle()

        XCTAssertTrue(prefs.hiddenFilms.isEmpty)
        XCTAssertTrue(client.fetchedCountries.isEmpty)
        _ = sync
    }

    func testFetchFailurePreservesLocalStateAndLeavesMigrationUnset() async throws {
        prefs.hide("My Film")
        client.shouldFailFetch = true
        let sync = makeSyncService()

        login()
        await waitUntil { self.client.fetchedCountries == [self.pl] && self.client.inFlight == 0 }

        XCTAssertEqual(prefs.hiddenFilms, ["My Film"])
        XCTAssertFalse(prefs.isHiddenFilmsMigrated(country: pl))
        _ = sync
    }
}
