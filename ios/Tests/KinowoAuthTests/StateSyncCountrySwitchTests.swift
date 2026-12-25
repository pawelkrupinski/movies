import XCTest
@testable import KinowoAuth

/// `StateSyncService` across a country switch: each country reconciled and kept in its own bucket.
final class StateSyncCountrySwitchTests: StateSyncServiceTestCase {

    // MARK: - Country switch

    func testCountrySwitchReconcilesTheNewlySelectedCountry() async throws {
        client.remote[pl] = []
        let sync = makeSyncService()
        login()
        await waitUntil { self.prefs.isHiddenFilmsMigrated(country: self.pl) }
        XCTAssertFalse(client.fetchedCountries.contains(unitedKingdom.code))

        client.remote[unitedKingdom.code] = ["UK Film"]
        prefs.setCountry(unitedKingdom)

        await waitUntil { self.prefs.isHiddenFilmsMigrated(country: self.unitedKingdom.code) }
        XCTAssertEqual(prefs.hiddenFilms, ["UK Film"])
        _ = sync
    }

    /// A country switch while the login reconcile's fetch is on the wire: the
    /// switch was only observed once that reconcile finished, so the new
    /// country went unsynced until the next resume.
    func testCountrySwitchDuringTheLoginReconcileReconcilesTheNewCountry() async throws {
        client.remote[pl] = ["PL Film"]
        client.remote[unitedKingdom.code] = ["UK Film"]
        let onTheWire = AsyncGate()
        client.fetchHold[pl] = onTheWire
        let sync = makeSyncService()
        login()
        await waitUntil { self.client.fetchedCountries.contains(self.pl) }

        prefs.setCountry(unitedKingdom)
        await letTheServiceHear() // the switch
        onTheWire.open()

        await waitUntil { self.prefs.isHiddenFilmsMigrated(country: self.pl) }
        await waitUntil { self.prefs.isHiddenFilmsMigrated(country: self.unitedKingdom.code) }
        XCTAssertEqual(prefs.hiddenFilms, ["UK Film"])
        XCTAssertEqual(prefs.hiddenFilms(country: pl), ["PL Film"])
        _ = sync
    }

    /// A hide belongs to the country it was made in, even when the country
    /// changes before the next main-queue turn: the edit was queued only after
    /// a hop to the main queue, under whatever country was selected by then.
    func testAHideIsSentToTheCountryItWasMadeIn() async throws {
        let sync = makeSyncService()
        login()
        await waitUntil { self.prefs.isHiddenFilmsMigrated(country: self.pl) }

        prefs.hide("PL Film")
        prefs.setCountry(unitedKingdom)

        await waitUntil { !self.client.hideCalls.isEmpty && self.client.inFlight == 0 }
        XCTAssertEqual(client.hideCalls.map(\.country), [pl])
        XCTAssertEqual(client.remote[pl], ["PL Film"])
        _ = sync
    }

    /// Switching to a country this device has never synced must show that
    /// country's bucket — not union the previous country's titles in and
    /// push them up as hides of the new one.
    func testCountrySwitchToUnsyncedCountryDoesNotLeakThePreviousCountrysHides() async throws {
        client.remote[pl] = ["PL Film"]
        let sync = makeSyncService()
        login()
        await waitUntil { self.prefs.hiddenFilms == ["PL Film"] }

        client.remote[unitedKingdom.code] = ["UK Film"]
        prefs.setCountry(unitedKingdom)

        await waitUntil { self.prefs.isHiddenFilmsMigrated(country: self.unitedKingdom.code) }
        XCTAssertEqual(prefs.hiddenFilms, ["UK Film"])
        XCTAssertTrue(client.hideCalls.isEmpty, "pushed another country's hides: \(client.hideCalls)")
        _ = sync
    }

    /// Switching BACK to an already-synced country answers 304 — the
    /// visible set must still become that country's own, not stay on the
    /// OTHER country's.
    func testCountrySwitchBackToASyncedCountryRestoresItsOwnSet() async throws {
        client.remote[pl] = ["PL Film"]
        client.remote[unitedKingdom.code] = ["UK Film"]
        let sync = makeSyncService()
        login()
        await waitUntil { self.prefs.hiddenFilms == ["PL Film"] }
        prefs.setCountry(unitedKingdom)
        await waitUntil { self.prefs.hiddenFilms == ["UK Film"] }

        // PL's bucket hasn't changed server-side, so a conditional GET with
        // PL's validators would answer 304.
        prefs.setCountry(Country.all.first { $0.code == pl }!)

        await waitUntil { self.prefs.hiddenFilms == ["PL Film"] }
        _ = sync
    }

    /// A reconcile still in flight when the user switches country must not
    /// land its (old-country) result over the newly selected country's set —
    /// it belongs in the old country's own bucket.
    func testReconcileResultForAPreviouslySelectedCountryLandsInItsOwnBucket() async throws {
        client.remote[pl] = ["PL Film"]
        client.remote[unitedKingdom.code] = ["UK Film"]
        let sync = makeSyncService()
        login()
        await waitUntil { self.prefs.hiddenFilms == ["PL Film"] }

        client.remote[pl] = ["PL Film", "PL Film 2"]
        let onTheWire = AsyncGate()
        client.fetchHold[pl] = onTheWire
        let slowResume = Task { await sync.reconcileCurrentCountry() }
        await waitUntil { self.client.fetchedCountries.count == 2 } // the slow fetch is on the wire
        prefs.setCountry(unitedKingdom)
        await waitUntil { self.prefs.hiddenFilms == ["UK Film"] }

        onTheWire.open()
        await slowResume.value
        XCTAssertEqual(prefs.hiddenFilms, ["UK Film"])
        XCTAssertEqual(prefs.hiddenFilms(country: pl), ["PL Film", "PL Film 2"])
    }

    /// `AuthService.user` re-publishes a non-nil profile whenever
    /// `checkSession()` re-runs (e.g. the root `.task` restarting after the
    /// language `.id` flips). A second non-nil emission must not stack a
    /// second set of change observers — every hide would then be PUT twice.
    func testRepeatedLoginEmissionPushesEachHideOnce() async throws {
        client.remote[pl] = []
        let sync = makeSyncService()
        login()
        await waitUntil { self.prefs.isHiddenFilmsMigrated(country: self.pl) }
        login()
        await settle() // the second emission is handled (or, wrongly, stacks observers)

        prefs.hide("New Hide")
        await waitUntil { self.client.hideCalls.count >= 1 && self.client.inFlight == 0 }
        await settle() // a stacked observer's second PUT would be here by now

        XCTAssertEqual(client.hideCalls.map(\.title), ["New Hide"])
        _ = sync
    }
}
