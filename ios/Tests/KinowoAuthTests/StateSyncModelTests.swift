import XCTest
import KinowoTestSupport
@testable import KinowoAuth

/// Model-based test of `StateSyncService`: seeded random sequences of what a
/// user, the network and the account's other devices do, checked against the
/// sync's invariants. The same alphabet and invariants run against Android
/// (`StateSyncModelTest`) and the web (`HiddenFilmsSyncModelSpec`).
///
/// THE ALPHABET: switch country, hide, a hide the server refuses for good (a
/// title over its length bound), unhide, clear, login, logout, resume (a
/// reconcile — the server answers 304 or 200 by its own content validator),
/// another device hiding / unhiding a title, the network going down, the
/// network coming back (reconnect + resume), a local language pick, another
/// device's language pick, and a stall / release of the responses on the
/// wire (so events interleave with requests the server applied but the device
/// hasn't heard back from).
///
/// THE INVARIANTS:
///  1. No title crosses countries: a title hidden in one country never reaches
///     another country's server bucket (checked after EVERY event) or local list.
///  2. Convergence: once the network is up, signed in and every country has
///     been reconciled, each country's local list IS its server list, and the
///     local language IS the account's.
///  3. No op lost: an edit made while signed in reaches the server unless
///     something later legitimately overrides it. Edits still queued at a
///     logout are forgotten with the session, so their titles are unconstrained;
///     the same holds for the last language pick made while signed in.
///
/// A failure prints the seed, the minimised sequence and the violation; paste
/// the sequence into a regression test beside `testALanguagePickQueuedAtLogout`.
@MainActor
final class StateSyncModelTests: XCTestCase {

    /// How many seeds to run: `SYNC_MODEL_SEEDS` (the nightly run sets
    /// thousands), else a push-sized default. The same knob as Android's
    /// `-PsyncModelSeeds`.
    private static let seeds: ClosedRange<UInt64> =
        1...(ProcessInfo.processInfo.environment["SYNC_MODEL_SEEDS"].flatMap(UInt64.init) ?? 200)

    func testRandomSequencesKeepTheSyncInvariants() async throws {
        for seed in Self.seeds {
            let events = SyncModel.generate(seed: seed)
            guard let violation = await SyncModel.violation(of: events) else { continue }
            let minimal = await SyncModel.minimise(events)
            let minimalViolation = await SyncModel.violation(of: minimal) ?? "?"
            XCTFail("""
                seed=\(seed) violates the sync model: \(minimalViolation)
                minimised sequence (\(minimal.count) of \(events.count) events):
                  \(minimal.map { "\($0)" }.joined(separator: ",\n  "))
                full-sequence violation: \(violation)
                """)
            return
        }
    }

    // Pinned shapes of the historical bugs, so they run whatever the seeds
    // generate: a write that failed offline (the pending-changes queue,
    // ec3af46b0), and a language pick still unsent at a logout.
    func testAFailedUnhideIsResentAfterReconnect() async {
        let violation = await SyncModel.violation(of: [.login, .hide, .networkDown, .unhide(0), .reconnect])
        XCTAssertNil(violation)
    }

    /// A hide refused for good sat at the head of the queue forever, holding
    /// every later edit back and the list off the server's.
    func testARefusedHideDoesNotHoldTheQueue() async {
        let violation = await SyncModel.violation(of: [.login, .hideRefused, .hide, .resume])
        XCTAssertNil(violation)
    }

    /// Seed 768 on Android: a pick back to the account's language after
    /// another pick's push FAILED was dropped as "nothing to send" — but a
    /// failed push leaves the account unknown (another device had moved it on
    /// meanwhile).
    func testAPickBackAfterAFailedPushIsStillSent() async {
        let violation = await SyncModel.violation(of: [.remoteLanguage("de"), .login, .networkDown,
                                                       .pickLanguage("es"), .remoteLanguage("pl"), .pickLanguage("de")])
        XCTAssertNil(violation)
    }

    // Shapes the stall/release events found on Android, pinned whatever the
    // seeds generate.

    /// Seed 49: a pick sent while a reconcile's fetch was on the wire lost to
    /// that fetch's older answer.
    func testAPickSentDuringAStalledFetchSurvivesItsAnswer() async {
        let violation = await SyncModel.violation(of: [.stall, .login, .pickLanguage("de"), .switchCountry("de"),
                                                       .logout, .switchCountry("de"), .login, .pickLanguage("en")])
        XCTAssertNil(violation)
    }

    /// Seed 1054: a write on the wire at a logout dequeued the next session's clear.
    func testAStalledWriteAcrossALogoutKeepsTheNextSessionsClear() async {
        let violation = await SyncModel.violation(of: [.login, .stall, .hide, .logout, .login, .clear])
        XCTAssertNil(violation)
    }

    /// Seed 1532: a repeated pick made while its twin was on the wire was
    /// taken as already sent.
    func testARepeatedPickDuringAStalledPushIsSentAgain() async {
        let violation = await SyncModel.violation(of: [.stall, .login, .pickLanguage("pl"), .pickLanguage("es"),
                                                       .remoteLanguage("en"), .pickLanguage("pl")])
        XCTAssertNil(violation)
    }

    /// A run that never goes quiet is a violation, not a silent pass: `quiesce`
    /// used to give up at its turn cap and let the invariants be checked
    /// against a device still mid-flight.
    func testARunThatNeverGoesQuietIsAViolation() async {
        // A response that never comes and that no `.stall` accounts for: the device is
        // busy for good. A turn limit well above the 20 idle turns quiescing needs (a
        // limit below them would call even an idle run never quiet), but far below the
        // ordinary 100 000, which a run that never settles would burn through in full.
        let violation = await SyncModel.violation(of: [.login], hangResponses: true, quiesceTurnLimit: 1_000)
        XCTAssertTrue(violation?.contains("never went quiet") == true, "got \(violation ?? "nil")")
    }

    /// The positive control: the same run, answered, goes quiet.
    func testTheSameRunAnsweredGoesQuiet() async {
        let violation = await SyncModel.violation(of: [.login])
        XCTAssertNil(violation)
    }

    func testALanguagePickQueuedAtLogout() async {
        let violation = await SyncModel.violation(of: [.login, .networkDown, .pickLanguage("de"), .logout, .reconnect])
        XCTAssertNil(violation)
    }
}
