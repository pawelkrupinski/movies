// CoreLocation isn't on swift-corelibs (Linux CI), so this suite compiles to
// nothing there and runs on the macOS `swift test` parity leg. No real
// `CLLocationManager` is touched: the resolver's two CoreLocation commands go
// through the `LocationRequesting` seam, and the delegate callbacks are driven
// directly, so nothing here can raise a permission dialog.
#if canImport(CoreLocation)
import CoreLocation
import os
import SwiftUI
import XCTest
@testable import KinowoCore

/// A file-scope constant rather than a test property: `async let` hands it to a
/// child task, which a main-actor-isolated property can't be.
private let cities = [
    City(slug: "poznan", name: "Poznań", lat: 52.4064, lon: 16.9252, country: "pl"),
    City(slug: "warszawa", name: "Warszawa", lat: 52.2297, lon: 21.0122, country: "pl"),
]
private let berlin = City(slug: "berlin", name: "Berlin", lat: 52.5200, lon: 13.4050, country: "de")

@MainActor
final class LocationCityResolverTests: XCTestCase {

    /// A fix at a coordinate, aged as CoreLocation would report it.
    private func fix(lat: Double, lon: Double, secondsOld: TimeInterval) -> CLLocation {
        CLLocation(
            coordinate: CLLocationCoordinate2D(latitude: lat, longitude: lon),
            altitude: 0,
            horizontalAccuracy: 100,
            verticalAccuracy: -1,
            timestamp: Date().addingTimeInterval(-secondsOld)
        )
    }

    /// A resolver over a requester whose location access is granted, holding
    /// `held` (no fix by default), its authorization deadline generous.
    private func grantedResolver(holding held: CLLocation? = nil, fixTimeout: TimeInterval = 30)
        -> (requester: RecordingLocationRequester, resolver: LocationCityResolver) {
        let requester = RecordingLocationRequester(status: granted, location: held)
        return (requester, LocationCityResolver(requester: requester, authorizationTimeout: 30, fixTimeout: fixTimeout))
    }

    /// `request`'s answer, or `nil` when none comes within five seconds — a
    /// request left holding a continuation nobody resumes fails the test
    /// instead of hanging the suite.
    private func answer<T: Sendable>(
        _ request: @escaping @MainActor () async -> T,
        file: StaticString = #filePath, line: UInt = #line
    ) -> Task<T?, Never> {
        let box = LockedAnswer<T>()
        return Task { @MainActor in
            await withCheckedContinuation { (done: CheckedContinuation<T?, Never>) in
                box.arm(done)
                Task { @MainActor in box.resume(await request()) }
                Task {
                    try? await Task.sleep(for: .seconds(5))
                    if box.resume(nil) { XCTFail("the request was never answered", file: file, line: line) }
                }
            }
        }
    }

    /// Poll until the resolver has reached the state `condition` names — it
    /// issues its CoreLocation commands only once it is awaiting the outcome.
    private func waitUntil(_ condition: () -> Bool, file: StaticString = #filePath, line: UInt = #line) async {
        let deadline = Date().addingTimeInterval(5)
        while !condition() {
            guard Date() < deadline else { return XCTFail("resolver never reached the awaited state", file: file, line: line) }
            try? await Task.sleep(for: .milliseconds(2))
        }
    }

    /// The first-launch permission dialog is the USER reading a system alert —
    /// the time they spend there must not burn the deadline for the fix. It
    /// used to: one timer covered dialog + fix, so anyone who took more than
    /// `fixTimeout` to tap "Allow" got `.unavailable` and the gate dropped them
    /// on the manual city list — the very list the fix they just granted was
    /// meant to skip.
    func testSlowPermissionGrantStillResolvesTheDetectedCity() async {
        let requester = RecordingLocationRequester(status: .notDetermined)
        let resolver = LocationCityResolver(requester: requester, authorizationTimeout: 30, fixTimeout: 0.1)

        async let outcome = resolver.resolve(in: "pl", cities: cities)
        await waitUntil { requester.authorizationRequests == 1 }

        // The user takes longer than the fix deadline to answer the dialog.
        try? await Task.sleep(for: .milliseconds(250))
        XCTAssertEqual(requester.authorizationRequests, 1)
        XCTAssertEqual(requester.locationRequests, 0, "no fix is asked for until the user has answered")

        requester.authorizationStatus = granted
        resolver.authorizationChanged(to: granted)
        // The held fix is read off the main thread first (none here), then the fix is asked for.
        await waitUntil { requester.locationRequests == 1 }
        XCTAssertEqual(requester.locationRequests, 1, "the grant is what asks for the fix")
        resolver.deliverFix(lat: 52.4064, lon: 16.9252)

        let result = await outcome
        XCTAssertEqual(result, .city(cities[0]))
    }

    /// The fix deadline still bites once we're actually waiting on the system:
    /// authorized, asked, nothing came back.
    func testAuthorizedButNoFixTimesOutToUnavailable() async {
        let (requester, resolver) = grantedResolver(fixTimeout: 0.05)

        let outcome = await resolver.resolve(in: "pl", cities: cities)

        XCTAssertEqual(outcome, .unavailable)
        XCTAssertEqual(requester.locationRequests, 1)
        XCTAssertEqual(requester.authorizationRequests, 0, "an authorized user is never re-prompted")
    }

    /// A dialog that never gets answered — Location Services off device-wide and
    /// the "Turn On" alert dismissed, where no authorization callback ever comes
    /// — must not leave the gate spinning forever.
    func testUnansweredPermissionDialogGivesUpAfterTheAuthorizationDeadline() async {
        let requester = RecordingLocationRequester(status: .notDetermined)
        let resolver = LocationCityResolver(requester: requester, authorizationTimeout: 0.05, fixTimeout: 30)

        let outcome = await resolver.resolve(in: "pl", cities: cities)

        XCTAssertEqual(outcome, .unavailable)
        XCTAssertEqual(requester.locationRequests, 0)
    }

    func testDeniedResolvesImmediatelyWithoutAskingForAFix() async {
        let requester = RecordingLocationRequester(status: .denied)
        let resolver = LocationCityResolver(requester: requester, authorizationTimeout: 30, fixTimeout: 30)

        let outcome = await resolver.resolve(in: "pl", cities: cities)

        XCTAssertEqual(outcome, .unavailable)
        XCTAssertEqual(requester.locationRequests, 0)
        XCTAssertEqual(requester.authorizationRequests, 0)
    }

    /// A denial delivered through the dialog ends the wait too, rather than
    /// leaving it to the authorization deadline.
    func testDenialThroughTheDialogEndsTheWait() async {
        let requester = RecordingLocationRequester(status: .notDetermined)
        let resolver = LocationCityResolver(requester: requester, authorizationTimeout: 30, fixTimeout: 30)

        async let outcome = resolver.resolve(in: "pl", cities: cities)
        await waitUntil { requester.authorizationRequests == 1 } // the dialog is up
        resolver.authorizationChanged(to: .denied)

        let result = await outcome
        XCTAssertEqual(result, .unavailable)
        XCTAssertEqual(requester.locationRequests, 0)
    }

    /// A fix outside every city's radius is still no city to offer.
    func testFixOutOfRangeResolvesToUnavailable() async {
        let (requester, resolver) = grantedResolver()

        async let outcome = resolver.resolve(in: "pl", cities: cities)
        await waitUntil { requester.locationRequests == 1 } // the resolver is now awaiting the fix
        resolver.deliverFix(lat: 0, lon: 0)

        let result = await outcome
        XCTAssertEqual(result, .unavailable)
    }

    /// `resolveAnyCountry` backs the manual picker's "use my location" button:
    /// unlike `resolve(in:cities:)`, it must resolve to a city whose country is
    /// NOT the one passed anywhere — there's no country to pass at all.
    func testResolveAnyCountryCrossesCountryBorders() async {
        let (requester, resolver) = grantedResolver()

        async let outcome = resolver.resolveAnyCountry(cities: cities + [berlin])
        await waitUntil { requester.locationRequests == 1 } // the resolver is now awaiting the fix
        resolver.deliverFix(lat: 52.5200, lon: 13.4050)

        let result = await outcome
        XCTAssertEqual(result, .city(berlin))
    }

    /// `resolveAnyCountry`'s genuine miss: a fix over 100 km from every city of
    /// every country stays `.unavailable`, same cutoff as the scoped resolver.
    func testResolveAnyCountryStillMissesWhenOutOfRangeOfEveryCountry() async {
        let (requester, resolver) = grantedResolver()

        async let outcome = resolver.resolveAnyCountry(cities: cities + [berlin])
        await waitUntil { requester.locationRequests == 1 } // the resolver is now awaiting the fix
        resolver.deliverFix(lat: 0, lon: 0)

        let result = await outcome
        XCTAssertEqual(result, .unavailable)
    }

    /// The fix CoreLocation is already holding answers outright. A fresh
    /// `requestLocation()` on a cold radio is seconds away at best and can fail
    /// indoors, and this is the gap that left an iPhone with working location
    /// staring at the manual city list — Android has always read its
    /// `lastLocation` first.
    func testACachedFixAnswersWithoutWaitingForAFreshOne() async {
        let (requester, resolver) = grantedResolver(holding: fix(lat: 52.4064, lon: 16.9252, secondsOld: 60))

        let outcome = await resolver.resolve(in: "pl", cities: cities)

        XCTAssertEqual(outcome, .city(cities[0]))
        XCTAssertEqual(requester.locationRequests, 0, "the held fix is the answer — nothing to wait for")
    }

    /// Old enough to have travelled, so a fresh fix is worth asking for.
    func testAStaleCachedFixStillAsksForAFreshOne() async {
        let (requester, resolver) = grantedResolver(holding: fix(lat: 52.2297, lon: 21.0122, secondsOld: 3600))

        async let outcome = resolver.resolve(in: "pl", cities: cities)
        await waitUntil { requester.locationRequests == 1 } // the resolver is now awaiting the fix
        XCTAssertEqual(requester.locationRequests, 1)
        resolver.deliverFix(lat: 52.4064, lon: 16.9252)

        let result = await outcome
        XCTAssertEqual(result, .city(cities[0]), "the fresh fix wins over the stale one")
    }

    /// An hours-old fix names the right city far more often than not, and the
    /// alternative is the list the user was trying to skip.
    func testAStaleFixIsBetterThanNoCityWhenTheFreshOneNeverLands() async {
        let (requester, resolver) = grantedResolver(holding: fix(lat: 52.2297, lon: 21.0122, secondsOld: 3600),
                                                    fixTimeout: 0.05)

        let outcome = await resolver.resolve(in: "pl", cities: cities)

        XCTAssertEqual(requester.locationRequests, 1)
        XCTAssertEqual(outcome, .city(cities[1]), "Warszawa, from the stale fix")
    }

    /// `kCLErrorLocationUnknown` is "not yet", not "never" — the radios warming
    /// up on a first launch. Giving up on it threw the whole gate away.
    func testATransientFailureAsksAgainWithinTheDeadline() async {
        let (requester, resolver) = grantedResolver()

        async let outcome = resolver.resolve(in: "pl", cities: cities)
        await waitUntil { requester.locationRequests == 1 } // the resolver is now awaiting the fix
        XCTAssertEqual(requester.locationRequests, 1)

        resolver.fixFailed(transient: true)
        XCTAssertEqual(requester.locationRequests, 2, "a transient miss is retried, not surrendered to")
        resolver.deliverFix(lat: 52.4064, lon: 16.9252)

        let result = await outcome
        XCTAssertEqual(result, .city(cities[0]))
    }

    /// The deadline is judged on the resolver's clock: a transient miss once that clock has passed the
    /// armed fix timeout is final, however little real time went by.
    func testATransientFailureAfterTheDeadlineGivesUp() async {
        let clock = SteppedClock(start: Date(timeIntervalSince1970: 1_795_262_400))
        let requester = RecordingLocationRequester(status: granted)
        let resolver = LocationCityResolver(requester: requester, clock: clock, authorizationTimeout: 30, fixTimeout: 30)

        async let outcome = resolver.resolve(in: "pl", cities: cities)
        await waitUntil { requester.locationRequests == 1 } // armed at the clock's start, due 30 s on
        clock.advance(by: 31)

        resolver.fixFailed(transient: true)

        let result = await outcome
        XCTAssertEqual(result, .unavailable)
        XCTAssertEqual(requester.locationRequests, 1, "past the deadline a transient miss is not retried")
    }

    /// A non-transient CoreLocation error has nothing to retry.
    func testAFinalFailureGivesUpWithoutRetrying() async {
        let (requester, resolver) = grantedResolver()

        async let outcome = resolver.resolve(in: "pl", cities: cities)
        await waitUntil { requester.locationRequests == 1 } // the resolver is now awaiting the fix
        resolver.fixFailed(transient: false)

        let result = await outcome
        XCTAssertEqual(result, .unavailable)
        XCTAssertEqual(requester.locationRequests, 1)
    }

    /// `resolveIfAuthorized` is the silent app-open check: never prompts, and
    /// hands back the raw coordinate rather than a city.
    func testResolveIfAuthorizedReturnsTheRawCoordinate() async {
        let (requester, resolver) = grantedResolver()

        async let coordinate = resolver.resolveIfAuthorized()
        await waitUntil { requester.locationRequests == 1 } // the resolver is now awaiting the fix
        resolver.deliverFix(lat: 52.2297, lon: 21.0122)

        let result = await coordinate
        XCTAssertEqual(result, LocationCityResolver.Coordinate(lat: 52.2297, lon: 21.0122))
        XCTAssertEqual(requester.authorizationRequests, 0)
    }

    /// The app-open "switch city?" check runs on the main actor at launch, and
    /// reading the held fix is a synchronous round trip to locationd. On a
    /// freshly booted device that round trip stalled for up to a minute, and
    /// with it the whole UI: XCUITest run 36157983964 lost its first two tests
    /// on a new simulator clone to an app that never went idle, its main thread
    /// parked in `CLLocationManager.location`. The read belongs off the main
    /// thread, both for the held fix and for the stale fallback.
    func testTheHeldFixIsNeverReadOnTheMainThread() async {
        let fresh = RecordingLocationRequester(
            status: granted,
            location: fix(lat: 52.2297, lon: 21.0122, secondsOld: 60)
        )
        let coordinate = await LocationCityResolver(requester: fresh, authorizationTimeout: 30, fixTimeout: 30)
            .resolveIfAuthorized()
        XCTAssertEqual(coordinate, LocationCityResolver.Coordinate(lat: 52.2297, lon: 21.0122))
        XCTAssertEqual(fresh.mainThreadLocationReads, 0, "the held fix was read on the main thread")

        let stale = RecordingLocationRequester(
            status: granted,
            location: fix(lat: 52.2297, lon: 21.0122, secondsOld: 3600)
        )
        let outcome = await LocationCityResolver(requester: stale, authorizationTimeout: 30, fixTimeout: 0.05)
            .resolve(in: "pl", cities: cities)
        XCTAssertEqual(outcome, .city(cities[1]), "Warszawa, from the stale fix")
        XCTAssertEqual(stale.mainThreadLocationReads, 0, "the stale fallback was read on the main thread")
    }

    /// The no-fix fallback reads the held fix AFTER the fix deadline has
    /// passed, so nothing else bounds that read. A locationd round trip that
    /// stalls (a freshly booted device) used to hold the gate open for as long
    /// as the stall lasted; past its own short deadline there is simply no fix.
    func testAStalledStaleFixReadStillEndsTheGateOnTime() async {
        let requester = RecordingLocationRequester(status: granted)
        let stall = DispatchSemaphore(value: 0)
        defer { for _ in 0..<4 { stall.signal() } }
        let resolver = LocationCityResolver(
            requester: requester,
            readHeldFix: { _ = stall.wait(timeout: .now() + 5); return nil },
            authorizationTimeout: 30, fixTimeout: 0.05, staleFixReadTimeout: 0.1
        )

        let started = Date()
        let outcome = await resolver.resolve(in: "pl", cities: cities)

        XCTAssertEqual(outcome, .unavailable)
        XCTAssertLessThan(Date().timeIntervalSince(started), 2, "the stalled read held the gate open")
    }

    func testResolveIfAuthorizedStaysSilentWhenNotAuthorized() async {
        let requester = RecordingLocationRequester(status: .notDetermined)
        let resolver = LocationCityResolver(requester: requester, authorizationTimeout: 30, fixTimeout: 30)

        let coordinate = await resolver.resolveIfAuthorized()

        XCTAssertNil(coordinate)
        XCTAssertEqual(requester.authorizationRequests, 0, "the silent check never raises the dialog")
        XCTAssertEqual(requester.locationRequests, 0)
    }

    /// A no-fix timeout on the silent check resolves the coordinate request,
    /// not the gate's `Outcome` one.
    func testResolveIfAuthorizedTimesOutToNil() async {
        let (requester, resolver) = grantedResolver(fixTimeout: 0.05)

        let coordinate = await resolver.resolveIfAuthorized()

        XCTAssertNil(coordinate)
        XCTAssertEqual(requester.locationRequests, 1)
    }

    /// The app builds ONE resolver (`KinowoApp`) for the gate, the picker's
    /// "use my location" button and the app-open "switch city?" check, so a
    /// silent coordinate check can still be in flight when the gate asks for a
    /// city (a country switch tears `ContentView` down mid-check). One fix
    /// answers both, and finishing the first must not disarm the deadline the
    /// other still waits on.
    func testOneFixAnswersACoordinateCheckAndACityRequestInFlightTogether() async {
        let (requester, resolver) = grantedResolver()

        let coordinate = answer { await resolver.resolveIfAuthorized() }
        await waitUntil { requester.locationRequests == 1 }
        let outcome = answer { await resolver.resolve(in: "pl", cities: cities) }
        await waitUntil { requester.locationRequests == 2 }
        resolver.deliverFix(lat: 52.4064, lon: 16.9252)

        let pickedCoordinate = await coordinate.value
        let pickedOutcome = await outcome.value
        XCTAssertEqual(pickedCoordinate, LocationCityResolver.Coordinate(lat: 52.4064, lon: 16.9252))
        XCTAssertEqual(pickedOutcome, .city(cities[0]))
    }

    /// With both requests in flight and no fix ever landing, the deadline ends
    /// both: neither waits forever on a fix the other's answer used up.
    func testTheDeadlineEndsEveryRequestInFlight() async {
        let (requester, resolver) = grantedResolver(fixTimeout: 0.05)

        let coordinate = answer { await resolver.resolveIfAuthorized() }
        let outcome = answer { await resolver.resolve(in: "pl", cities: cities) }

        let pickedCoordinate = await coordinate.value
        let pickedOutcome = await outcome.value
        XCTAssertEqual(pickedCoordinate, .some(nil))
        XCTAssertEqual(pickedOutcome, .unavailable)
    }

    /// A second city request while one is in flight supersedes it: the first
    /// caller is answered `.unavailable` (its manual list) rather than left
    /// awaiting a continuation nobody holds any more.
    func testASecondCityRequestSupersedesTheFirst() async {
        let (requester, resolver) = grantedResolver()

        let first = answer { await resolver.resolve(in: "pl", cities: cities) }
        await waitUntil { requester.locationRequests == 1 }
        let second = answer { await resolver.resolveAnyCountry(cities: cities) }
        await waitUntil { requester.locationRequests == 2 }
        resolver.deliverFix(lat: 52.2297, lon: 21.0122)

        let firstOutcome = await first.value
        let secondOutcome = await second.value
        XCTAssertEqual(firstOutcome, .unavailable)
        XCTAssertEqual(secondOutcome, .city(cities[1]))
    }

    /// Likewise a second silent check supersedes the first, answered `nil`.
    func testASecondCoordinateCheckSupersedesTheFirst() async {
        let (requester, resolver) = grantedResolver()

        let first = answer { await resolver.resolveIfAuthorized() }
        await waitUntil { requester.locationRequests == 1 }
        let second = answer { await resolver.resolveIfAuthorized() }
        await waitUntil { requester.locationRequests == 2 }
        resolver.deliverFix(lat: 52.2297, lon: 21.0122)

        let firstCoordinate = await first.value
        let secondCoordinate = await second.value
        XCTAssertEqual(firstCoordinate, .some(nil))
        XCTAssertEqual(secondCoordinate, LocationCityResolver.Coordinate(lat: 52.2297, lon: 21.0122))
    }

    /// `KinowoApp` holds the resolver as a `@StateObject`: its autoclosure builds the resolver once, never on
    /// a struct init that SwiftUI throws away (a `@State` initial value is built on every one — a fresh
    /// `CLLocationManager` each time). The app is in no test target; this pins what it relies on.
    @MainActor
    func testHeldAsAStateObjectTheResolverIsNotBuiltByAViewInit() {
        var built = 0
        func make() -> LocationCityResolver {
            built += 1
            return LocationCityResolver(requester: RecordingLocationRequester(status: .notDetermined), authorizationTimeout: 30, fixTimeout: 30)
        }
        _ = StateObject(wrappedValue: make())
        _ = StateObject(wrappedValue: make())
        XCTAssertEqual(built, 0)
    }
}
#endif
