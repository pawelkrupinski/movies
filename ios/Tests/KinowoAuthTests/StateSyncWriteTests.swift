import XCTest
@testable import KinowoAuth

/// `StateSyncService`'s hidden-film writes: sent at once, resent after a failure, a refused
/// hide dropped, and responses racing edits and logouts.
final class StateSyncWriteTests: StateSyncServiceTestCase {

    /// A hide the server refuses for good (a title over its length bound: a
    /// 400) can never land: kept queued, it was re-sent on every reconcile and
    /// held back every edit queued behind it, and the reconcile never fetched
    /// again. It is dropped — as the web drops it — the edits behind it land,
    /// and the server's list replaces the title nobody will ever store.
    func testAHideRefusedForGoodIsDroppedAndTheEditsBehindItLand() async throws {
        let sync = makeSyncService()
        login()
        await waitUntil { self.prefs.isHiddenFilmsMigrated(country: self.pl) }

        let overLong = String(repeating: "x", count: FakeHiddenFilmsClient.maxTitleLength + 1)
        prefs.hide(overLong)
        prefs.hide("Film A")
        await waitUntil { self.client.remote[self.pl] == ["Film A"] }
        await waitUntil { self.prefs.pendingHiddenFilmsChanges(country: self.pl).isEmpty }

        let refusedSends = client.hideCalls.filter { $0.title == overLong }.count
        await sync.reconcileCurrentCountry()
        XCTAssertEqual(client.hideCalls.filter { $0.title == overLong }.count, refusedSends,
                       "the refused hide must not be sent again")
        XCTAssertEqual(prefs.hiddenFilms(country: pl), ["Film A"])
        _ = sync
    }

    /// The same refusal met by a first sign-in's union: it must not stop the
    /// country migrating (every later reconcile would redo the union and meet
    /// it again), and the list still ends on the server's.
    func testAHideRefusedForGoodInTheFirstSyncUnionStillMigrates() async throws {
        let overLong = String(repeating: "x", count: FakeHiddenFilmsClient.maxTitleLength + 1)
        prefs.hide(overLong)
        prefs.hide("Film A")
        let sync = makeSyncService()
        login()
        await waitUntil { self.prefs.isHiddenFilmsMigrated(country: self.pl) }
        XCTAssertEqual(client.remote[pl], ["Film A"])

        await sync.reconcileCurrentCountry()
        XCTAssertEqual(prefs.hiddenFilms(country: pl), ["Film A"])
        XCTAssertEqual(client.hideCalls.filter { $0.title == overLong }.count, 1,
                       "the refused hide must not be sent again")
        _ = sync
    }

    /// The first sign-in's union uploads each local-only title while the user
    /// can already edit: an unhide of one of them, sent beside the union's own
    /// hide, could reach the server first and leave the title hidden there but
    /// not here — with validators vouching for the server's set, so every
    /// later fetch was a 304 that kept the two apart. The union's hides go
    /// through the edit queue instead, so the user's edit is sent after them.
    func testAnUnhideDuringTheFirstSyncUnionLandsAfterItsHide() async throws {
        prefs.hide("Local Only")
        client.remote[pl] = []
        let gate = AsyncGate()
        client.beforeWriteApplied = { [client] in
            if client!.hideCalls.count == 1 && client!.unhideCalls.isEmpty { await gate.wait() }
        }
        let sync = makeSyncService()
        login()
        await waitUntil { self.client.hideCalls.count == 1 } // the union's hide, on its way

        prefs.unhide("Local Only")
        await settle() // an unhide sent beside it lands first
        gate.open()
        await waitUntil { self.prefs.isHiddenFilmsMigrated(country: self.pl) && self.client.inFlight == 0 }
        await waitUntil { self.prefs.pendingHiddenFilmsChanges(country: self.pl).isEmpty && self.client.inFlight == 0 }

        await sync.reconcileCurrentCountry()
        XCTAssertEqual(prefs.hiddenFilms(country: pl), [])
        XCTAssertEqual(client.remote[pl], [])
    }

    // MARK: - Immediate (non-debounced) writes

    /// A write sent "immediately" is on the wire within this many main-queue
    /// turns of the edit (the edit's Task, the flush's Task, the request).
    private let immediateTurns = 10

    func testHideFiresImmediatelyNoDebounce() async throws {
        client.remote[pl] = []
        let sync = makeSyncService()
        login()
        await waitUntil { self.prefs.isHiddenFilmsMigrated(country: self.pl) }

        prefs.hide("New Hide")

        // The OLD debounce was 400ms — a push sent within a few main-queue
        // turns, with no time passing on any clock, proves there's no debounce
        // left for hiddenFilms.
        await waitUntil(turns: immediateTurns) { !self.client.hideCalls.isEmpty }
        XCTAssertEqual(client.hideCalls.last?.title, "New Hide")
        await waitUntil { self.prefs.pendingHiddenFilmsChanges(country: self.pl).isEmpty }
        XCTAssertEqual(prefs.hiddenFilmsValidators(country: pl).etag, client.etagOf(pl))
        _ = sync
    }

    func testUnhideFiresImmediately() async throws {
        client.remote[pl] = ["Was Hidden"]
        let sync = makeSyncService()
        login()
        await waitUntil { self.prefs.hiddenFilms == ["Was Hidden"] }

        prefs.unhide("Was Hidden")

        await waitUntil(turns: immediateTurns) { !self.client.unhideCalls.isEmpty }
        XCTAssertEqual(client.unhideCalls.last?.title, "Was Hidden")
        _ = sync
    }

    func testUnhideAllCallsClearNotIndividualUnhides() async throws {
        client.remote[pl] = ["A", "B"]
        let sync = makeSyncService()
        login()
        await waitUntil { self.prefs.hiddenFilms == ["A", "B"] }

        prefs.unhideAll()

        await waitUntil(turns: immediateTurns) { !self.client.clearCalls.isEmpty }
        XCTAssertEqual(client.clearCalls, [pl])
        XCTAssertTrue(client.unhideCalls.isEmpty)
        _ = sync
    }

    /// A hide whose push failed used to be left to a "later reconcile" that
    /// never re-sent it: the conditional fetch answered 304 (or a 200 without
    /// the title, dropping it locally). The failed write is queued and the
    /// next reconcile sends it before it fetches.
    func testAFailedHidePushIsResentOnTheNextReconcile() async throws {
        client.remote[pl] = []
        let sync = makeSyncService()
        login()
        await waitUntil { self.prefs.isHiddenFilmsMigrated(country: self.pl) }

        client.shouldFailWrite = true
        prefs.hide("Offline Hide")
        await waitUntil { self.client.hideCalls.count == 1 && self.client.inFlight == 0 }

        client.shouldFailWrite = false
        await sync.reconcileCurrentCountry()

        XCTAssertEqual(client.hideCalls.map(\.title), ["Offline Hide", "Offline Hide"])
        XCTAssertEqual(prefs.hiddenFilms, ["Offline Hide"])
        XCTAssertEqual(prefs.pendingHiddenFilmsChanges(country: pl), [])
        _ = sync
    }

    /// Failed unhide: the reconcile must not resurrect the title from the
    /// server's stale set before the unhide reaches it.
    func testAFailedUnhidePushIsResentBeforeTheReconcileFetches() async throws {
        client.remote[pl] = ["Was Hidden"]
        let sync = makeSyncService()
        login()
        await waitUntil { self.prefs.hiddenFilms == ["Was Hidden"] }

        client.shouldFailWrite = true
        prefs.unhide("Was Hidden")
        await waitUntil { self.client.unhideCalls.count == 1 && self.client.inFlight == 0 }

        client.shouldFailWrite = false
        await sync.reconcileCurrentCountry()

        XCTAssertEqual(client.unhideCalls.count, 2)
        XCTAssertEqual(prefs.hiddenFilms, [])
        _ = sync
    }

    /// A hide made while a reconcile's fetch is on the wire is newer than the
    /// set that fetch carries: applying the response would drop it locally
    /// (and store validators for a set this device no longer holds) until the
    /// next resume. The reconcile leaves local alone; the hide's own write
    /// brings the server level. Mirrors Android.
    func testAHideMadeDuringAReconcileFetchSurvivesItsResponse() async throws {
        client.remote[pl] = []
        let sync = makeSyncService()
        login()
        await waitUntil { self.prefs.isHiddenFilmsMigrated(country: self.pl) }

        // The server's answer, read before the hide reaches it.
        client.remote[pl] = ["Elsewhere"] // another device
        let onTheWire = AsyncGate()
        client.fetchHold[pl] = onTheWire
        let fetchesBefore = client.fetchedCountries.count
        let reconcile = Task { await sync.reconcileCurrentCountry() }
        await waitUntil { self.client.fetchedCountries.count > fetchesBefore }
        prefs.hide("Mid Fetch")
        onTheWire.open()
        await reconcile.value

        XCTAssertEqual(prefs.hiddenFilms, ["Mid Fetch"])
        client.fetchHold[pl] = nil
        await sync.reconcileCurrentCountry()
        XCTAssertEqual(prefs.hiddenFilms, ["Elsewhere", "Mid Fetch"])
    }

    /// An edit still on the wire at a logout: the logout forgets the queue,
    /// and the next session queues its own edits. When the old response
    /// lands it must not dequeue the NEW session's first edit as if it were
    /// the one just sent — that edit would never reach the server. Mirrors Android.
    func testAResponseLandingAfterALogoutLeavesTheNextSessionsQueueAlone() async throws {
        let sync = makeSyncService()
        login()
        await waitUntil { self.prefs.isHiddenFilmsMigrated(country: self.pl) }

        let gate = AsyncGate()
        client.beforeWriteResponse = { await gate.wait() }
        prefs.hide("First")
        await waitUntil { self.client.remote[self.pl] == ["First"] } // applied, response on the wire
        account.user = nil
        await waitUntil { !self.prefs.isHiddenFilmsMigrated(country: self.pl) }
        let fetchesBefore = languageClient.fetchesStarted
        login()
        await waitUntil { self.languageClient.fetchesStarted > fetchesBefore } // the new session's reconcile started, so it is observing edits
        client.beforeWriteResponse = nil
        prefs.unhideAll()
        await waitUntil { self.prefs.pendingHiddenFilmsChanges(country: self.pl) == [.clearedAll] }
        gate.open()

        await waitUntil { self.client.clearCalls == [self.pl] && self.client.inFlight == 0 }
        XCTAssertEqual(client.remote[pl], [])
        _ = sync
    }

    /// The login reconcile's first-sync fetch still on the wire at a logout:
    /// when it lands it must neither queue this device's hides — the next
    /// sign-in would send them to whichever account that is — nor merge the
    /// signed-out account's set into the device's. Mirrors Android.
    func testAFirstSyncFetchLandingAfterALogoutQueuesNothingForTheNextAccount() async throws {
        prefs.hide("Mine")
        client.remote[pl] = ["Theirs"]
        let gate = AsyncGate()
        client.beforeFetchResponse = { await gate.wait() }
        let sync = makeSyncService()
        login()
        await waitUntil { self.client.fetchedCountries.contains(self.pl) } // parked on the wire
        account.user = nil
        await letTheServiceHear() // the logout
        gate.open()
        await waitUntil { self.client.inFlight == 0 }
        await settle()

        XCTAssertEqual(prefs.pendingHiddenFilmsChanges(country: pl), [])
        XCTAssertEqual(prefs.hiddenFilms(country: pl), ["Mine"])
        XCTAssertTrue(client.hideCalls.isEmpty)
        _ = sync
    }

    /// A write's response is the server's WHOLE set. Its validators vouch for
    /// that set only — when it differs from the local bucket (another device
    /// changed it), storing them would make the next fetch a 304 that hides
    /// the difference forever. They are dropped instead.
    func testAPushResponseThatDiffersFromLocalDropsTheValidators() async throws {
        client.remote[pl] = ["A"]
        let sync = makeSyncService()
        login()
        await waitUntil { self.prefs.hiddenFilms == ["A"] }

        client.remote[pl]?.insert("From Elsewhere") // another device, since the last fetch
        prefs.hide("New")
        await waitUntil { !self.client.hideCalls.isEmpty }
        await waitUntil { self.prefs.pendingHiddenFilmsChanges(country: self.pl).isEmpty }

        XCTAssertNil(prefs.hiddenFilmsValidators(country: pl).etag)
        _ = sync
    }
}
