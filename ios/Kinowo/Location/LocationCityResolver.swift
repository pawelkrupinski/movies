// CoreLocation isn't on swift-corelibs, so on Linux this file compiles to
// nothing and `KinowoCore` is the Foundation-only module it has always been.
// On macOS / iOS it compiles into the module, which is what lets the resolver's
// timing be unit-tested through the `LocationRequesting` seam below. The Xcode
// app target compiles the same file directly.
#if canImport(CoreLocation)
import Foundation
import CoreLocation
import os

/// The two CoreLocation commands the city gate issues, and the authorization
/// status. Behind a seam so a test can drive the resolver's timing — a slow
/// permission grant, a fix that never lands — without a device, a dialog, or a
/// real fix. `CLLocationManager` is the production implementation; it already
/// has all three members. The fix
/// CoreLocation already holds is NOT read through this seam but through the
/// resolver's `readHeldFix`, which runs off the main thread and so must be
/// `@Sendable` — this seam is main-actor-only and need not be.
protocol LocationRequesting: AnyObject {
    var authorizationStatus: CLAuthorizationStatus { get }
    func requestWhenInUseAuthorization()
    func requestLocation()
}

extension CLLocationManager: LocationRequesting {}

/// One-shot Core Location wrapper for the first-launch city gate. Asks for
/// when-in-use authorization, takes a single fix, and resolves it to the
/// nearest known `City` (or `nil` when denied / restricted / unavailable /
/// timed out / out of range). Owns no persistence — the caller decides what
/// to do with the result.
///
/// The pure pick (`City.nearestWithin100km`) lives in `City.swift` and is
/// unit-tested cross-platform; what this class owns, and what
/// `LocationCityResolverTests` covers, is the ORDER and the DEADLINES.
///
/// Built ONCE, by the composition root (`KinowoApp`), and handed to the gate,
/// the picker's "use my location" button and `ContentView`'s app-open "switch
/// city?" check through the environment. So two requests can be in flight at
/// once — at most one city `Outcome` and one bare `Coordinate`: one fix answers
/// both, the deadline ends both, and a second request of the same kind
/// supersedes the first (answered `.unavailable` / `nil`).
///
/// An `ObservableObject` though it publishes nothing: so the app holds it as a
/// `@StateObject`, whose autoclosure builds it once. Held as `@State`, its
/// initial value runs on every struct init — a fresh `CLLocationManager` and
/// delegate each time, thrown away.
@MainActor
final class LocationCityResolver: NSObject, ObservableObject, CLLocationManagerDelegate {
    enum Outcome: Equatable {
        /// A fix landed inside a known city's 100 km radius.
        case city(City)
        /// No city to offer — denied, restricted, no fix, timed out, or the
        /// nearest city is too far. The caller falls back to manual choice.
        case unavailable

        /// The city found, nil when there is none to offer.
        var city: City? {
            guard case .city(let found) = self else { return nil }
            return found
        }
    }

    /// A single coordinate fix — what the "switch city?" check needs from a
    /// re-open, separate from the gate's nearest-`City` `Outcome`.
    struct Coordinate: Equatable {
        let lat: Double
        let lon: Double
    }

    private let requester: LocationRequesting
    /// Reads the fix CoreLocation holds; always called off the main thread.
    private let readHeldFix: @Sendable () -> CLLocation?
    /// How long to wait on the PERMISSION DIALOG. Generous, because it measures
    /// the user reading a system alert, not the system doing work: its only job
    /// is to stop the gate spinning forever when no dialog ever appears
    /// (Location Services off device-wide and the "Turn On" alert dismissed,
    /// where no authorization callback follows).
    private let authorizationTimeout: TimeInterval
    /// How long to wait on the FIX once we've actually asked for one. Armed at
    /// each `requestLocation()` and never before — the dialog's wall-clock must
    /// not eat it, or a user who takes a moment to tap "Allow" is dropped on the
    /// manual city list the fix was meant to skip.
    private let fixTimeout: TimeInterval
    /// How long the no-fix fallback waits on its read of the held fix. That
    /// read runs once the fix deadline has already passed, so nothing else
    /// bounds it: a locationd round trip that stalls (a freshly booted device)
    /// would otherwise hold the gate — or the silent "switch city?" check —
    /// open for as long as the stall lasts. Past this, there is no fix.
    private let staleFixReadTimeout: TimeInterval
    /// Country whose cities the gate resolves a fix against — set by `resolve`
    /// so a fix is matched only to cities the SELECTED country serves (a Polish
    /// fix never resolves to a UK region, or vice versa). `nil` means unscoped
    /// — set by `resolveAnyCountry`, the manual "use my location" button's own
    /// search, which must find the right city even when the country tab open
    /// at the moment isn't the one the device is actually in.
    private var countryCode: String?
    /// The live catalog cities to match a fix against — passed by `resolve` so
    /// the resolver reflects a server-fetched catalog, not a static list.
    private var cities: [City] = []
    /// A fix CoreLocation already holds is as good as a fresh one for picking a
    /// CITY if it is this recent (`HeldFixRoute`). Older than this we ask for a
    /// fresh one, but still fall back to the stale fix rather than answering
    /// "no city".
    private let maxCachedFixAge: TimeInterval = 15 * 60
    private var continuation: CheckedContinuation<Outcome, Never>?
    private var coordinateContinuation: CheckedContinuation<Coordinate?, Never>?
    private var timeoutTask: Task<Void, Never>?
    /// When the in-flight fix request gives up. Kept alongside `timeoutTask` so
    /// a transient failure can tell "there is still time to ask again" from
    /// "we are out of time".
    private var fixDeadline: Date?
    /// Asked once per decision (arming the deadline, judging a failed fix against it).
    private let clock: any Clock
    private let log = Logger(subsystem: "dev.kinowo.Kinowo", category: "citygate")

    /// Production: a real `CLLocationManager`, held through `requester` and
    /// wired to deliver its callbacks here.
    ///
    /// The held fix is read from a SEPARATE manager made for that read. A
    /// manager holds its own lock across the locationd round trip, so reading
    /// `requester` off the main thread would only move the stall: the main
    /// thread's next `authorizationStatus` waited on that lock instead
    /// (sampled on a fresh simulator clone, 2026-09-25).
    convenience init(clock: any Clock, authorizationTimeout: TimeInterval = 60, fixTimeout: TimeInterval = 8,
                     staleFixReadTimeout: TimeInterval = 2) {
        let manager = CLLocationManager()
        self.init(requester: manager, readHeldFix: { CLLocationManager().location }, clock: clock,
                  authorizationTimeout: authorizationTimeout, fixTimeout: fixTimeout,
                  staleFixReadTimeout: staleFixReadTimeout)
        manager.delegate = self
        manager.desiredAccuracy = kCLLocationAccuracyKilometer
    }

    /// `readHeldFix` answers the most recent fix CoreLocation already holds, if
    /// any. Usually it answers outright — see `requestFix()` — but it is a
    /// synchronous round trip to locationd, so it is only ever called off the
    /// main thread (see `heldFix()`).
    init(requester: LocationRequesting, readHeldFix: @escaping @Sendable () -> CLLocation?,
         clock: any Clock = SystemClock(), authorizationTimeout: TimeInterval = 60, fixTimeout: TimeInterval = 8,
         staleFixReadTimeout: TimeInterval = 2) {
        self.requester = requester
        self.clock = clock
        self.readHeldFix = readHeldFix
        self.authorizationTimeout = authorizationTimeout
        self.fixTimeout = fixTimeout
        self.staleFixReadTimeout = staleFixReadTimeout
        super.init()
    }

    /// Request authorization + a single fix and resolve to an `Outcome`,
    /// matching the fix against `countryCode`'s cities. Always returns (never
    /// throws): every failure mode maps to `.unavailable` so the gate can show
    /// the manual picker.
    func resolve(in countryCode: String, cities: [City]) async -> Outcome {
        self.countryCode = countryCode
        self.cities = cities
        return await withCheckedContinuation { (cont: CheckedContinuation<Outcome, Never>) in
            supersedeOutcome(with: cont)
            self.log.notice("gate: resolving in \(countryCode, privacy: .public) against \(cities.count, privacy: .public) cities, authorization=\(self.requester.authorizationStatus.rawValue, privacy: .public)")
            start(for: requester.authorizationStatus)
        }
    }

    /// Like `resolve(in:cities:)`, but unscoped — matches the fix against
    /// every country's cities rather than one. Backs the manual picker's "use
    /// my location" button, which should find the right city even when the
    /// country tab currently open isn't the one the device is actually in.
    func resolveAnyCountry(cities: [City]) async -> Outcome {
        self.countryCode = nil
        self.cities = cities
        return await withCheckedContinuation { (cont: CheckedContinuation<Outcome, Never>) in
            supersedeOutcome(with: cont)
            self.log.notice("gate: resolving across every country against \(cities.count, privacy: .public) cities, authorization=\(self.requester.authorizationStatus.rawValue, privacy: .public)")
            start(for: requester.authorizationStatus)
        }
    }

    /// Take a single fix **only when location is already authorized**, never
    /// prompting for permission. Used by the app-open "you're nearer another
    /// city" check, which must stay silent for users who haven't granted (or
    /// have denied) access. Returns the coordinate, or `nil` when not
    /// authorized / no fix / timed out.
    func resolveIfAuthorized() async -> Coordinate? {
        switch requester.authorizationStatus {
        case .authorizedWhenInUse, .authorizedAlways:
            break
        default:
            return nil
        }
        return await withCheckedContinuation { (cont: CheckedContinuation<Coordinate?, Never>) in
            let superseded = coordinateContinuation
            coordinateContinuation = cont
            superseded?.resume(returning: nil)
            requestFix()
        }
    }

    /// Park `cont` as THE city request, answering the one it replaces.
    private func supersedeOutcome(with cont: CheckedContinuation<Outcome, Never>) {
        let superseded = continuation
        continuation = cont
        superseded?.resume(returning: .unavailable)
    }

    // MARK: - Flow

    private func start(for status: CLAuthorizationStatus) {
        switch status {
        case .notDetermined:
            armTimeout(authorizationTimeout)
            requester.requestWhenInUseAuthorization()
        case .authorizedWhenInUse, .authorizedAlways:
            requestFix()
        case .denied, .restricted:
            finish(.unavailable)
        @unknown default:
            finish(.unavailable)
        }
    }

    /// Ask for a fix — but read the one CoreLocation already holds first. A
    /// fresh `requestLocation()` on a cold radio is seconds away at best and
    /// can fail outright indoors, while the cached fix is there immediately and
    /// is plenty to name a city. The Android gate has always read its
    /// `lastLocation` this way; iOS only ever waited for a fresh fix, which is
    /// why the same phone in the same place could be offered a city on one
    /// platform and the manual list on the other.
    ///
    /// The fix deadline is armed before the held fix is read, so a read that
    /// stalls is bounded by it like a fix that never lands.
    private func requestFix() {
        armTimeout(fixTimeout)
        Task {
            let cached = await heldFix()
            guard isAwaitingOutcome else { return }
            let now = clock.now()
            let held = cached.map { ($0, Self.age(of: $0, at: now)) }
            switch HeldFixRoute.of(held, maxAge: maxCachedFixAge) {
            case .use(let fix, age: let age):
                log.notice("gate: using the fix CoreLocation already held (\(Int(age), privacy: .public)s old)")
                deliver(fix)
            case .askFresh:
                log.notice("gate: asking CoreLocation for a fresh fix")
                requester.requestLocation()
            }
        }
    }

    /// The held fix, read off the main thread. The real getter is a
    /// synchronous XPC round trip to locationd, and on a freshly booted device
    /// that round trip stalled for most of a minute: read from the main actor
    /// it froze the whole UI at launch (the app-open "switch city?" check), and
    /// XCUITest run 36157983964 lost the first two tests on a new simulator
    /// clone to an app that never went idle.
    private func heldFix() async -> CLLocation? {
        let read = readHeldFix
        return await Task.detached { read() }.value
    }

    /// `heldFix()`, but `nil` once `seconds` pass without an answer. The read
    /// itself can't be cancelled (it's a synchronous XPC call), so a stalled
    /// one finishes on its own thread and its late answer is dropped.
    private func heldFix(within seconds: TimeInterval) async -> CLLocation? {
        let read = readHeldFix
        return await withCheckedContinuation { (cont: CheckedContinuation<CLLocation?, Never>) in
            let first = FirstAnswer(cont)
            Task.detached { first.resume(read()) }
            Task.detached {
                try? await Task.sleep(for: .seconds(seconds))
                first.resume(nil)
            }
        }
    }

    private static func age(of location: CLLocation, at now: Date) -> TimeInterval {
        max(0, now.timeIntervalSince(location.timestamp))
    }

    private func deliver(_ location: CLLocation) {
        deliverFix(lat: location.coordinate.latitude, lon: location.coordinate.longitude)
    }

    /// Whether a request is in flight. CoreLocation also calls the
    /// authorization delegate when the delegate is first set, so without this
    /// the resolver would consume a fix — and arm a deadline that later expires
    /// over someone else's request — before anyone asked it for anything.
    private var isAwaitingOutcome: Bool { continuation != nil || coordinateContinuation != nil }

    /// The authorization answer, however it arrived. Internal so a test can
    /// deliver it without a dialog.
    func authorizationChanged(to status: CLAuthorizationStatus) {
        guard isAwaitingOutcome else { return }
        log.notice("gate: authorization is now \(status.rawValue, privacy: .public)")
        switch status {
        case .authorizedWhenInUse, .authorizedAlways:
            requestFix()
        case .denied, .restricted:
            finish(.unavailable)
        case .notDetermined:
            break // still waiting on the prompt
        @unknown default:
            finish(.unavailable)
        }
    }

    /// A fix, however it arrived. A bare-coordinate request (the "switch city?"
    /// check) wants it raw; the gate's request wants it resolved to a `City`.
    func deliverFix(lat: Double, lon: Double) {
        guard isAwaitingOutcome else { return }
        finishCoordinate(Coordinate(lat: lat, lon: lon))
        guard continuation != nil else { return }
        let city = countryCode.map { cities.nearestWithin100km(lat: lat, lon: lon, inCountry: $0) }
            ?? cities.nearestWithin100km(lat: lat, lon: lon)
        if let city {
            log.notice("gate: fix resolved to \(city.slug, privacy: .public)")
            finish(.city(city))
        } else {
            log.notice("gate: fix landed over 100 km from every \(self.countryCode ?? "known", privacy: .public) city — falling back to the manual list")
            finish(.unavailable)
        }
    }

    /// A fix attempt that failed or came back empty. `kCLErrorLocationUnknown`
    /// is CoreLocation saying "not yet", not "never" — the radios are warming
    /// up, which is exactly what a first launch looks like — so ask again while
    /// there is still time on the deadline instead of throwing the gate away on
    /// the first stumble.
    func fixFailed(transient: Bool) {
        guard isAwaitingOutcome else { return }
        let now = clock.now()
        switch FixRetry.of(transient: transient, deadline: fixDeadline, now: now) {
        case .askAgain:
            log.notice("gate: no fix yet — asking again")
            requester.requestLocation()
        case .giveUp:
            deliverNoFix()
        }
    }

    /// Fail every request in flight: the coordinate request resolves to
    /// `nil`, the gate's `Outcome` request to `.unavailable`. A fix we can
    /// no longer get fresh is still worth answering with a STALE one — an
    /// hours-old fix names the right city far more often than not, and the
    /// alternative is handing the user a 41-city list they already told us they
    /// did not want to read.
    func deliverNoFix() {
        fixDeadline = nil
        Task {
            let stale = await heldFix(within: staleFixReadTimeout)
            guard isAwaitingOutcome else { return }
            if let stale {
                log.notice("gate: no fresh fix — falling back to a \(Int(Self.age(of: stale, at: self.clock.now())), privacy: .public)s-old one")
                deliver(stale)
                return
            }
            log.notice("gate: no fix at all — falling back to the manual list")
            finishCoordinate(nil)
            finish(.unavailable)
        }
    }

    // MARK: - Deadlines

    private func armTimeout(_ seconds: TimeInterval) {
        timeoutTask?.cancel()
        fixDeadline = clock.now().addingTimeInterval(seconds)
        timeoutTask = Task { [weak self] in
            try? await Task.sleep(for: .seconds(seconds))
            guard !Task.isCancelled else { return }
            self?.deliverNoFix()
        }
    }

    private func cancelTimeout() {
        timeoutTask?.cancel()
        timeoutTask = nil
        fixDeadline = nil
    }

    private func finish(_ outcome: Outcome) {
        guard let cont = continuation else { return }
        continuation = nil
        cancelTimeoutWhenIdle()
        cont.resume(returning: outcome)
    }

    private func finishCoordinate(_ coordinate: Coordinate?) {
        guard let cont = coordinateContinuation else { return }
        coordinateContinuation = nil
        cancelTimeoutWhenIdle()
        cont.resume(returning: coordinate)
    }

    /// The deadline belongs to every request in flight: only the last one
    /// to finish disarms it.
    private func cancelTimeoutWhenIdle() {
        if !isAwaitingOutcome { cancelTimeout() }
    }

    // MARK: - CLLocationManagerDelegate

    nonisolated func locationManagerDidChangeAuthorization(_ manager: CLLocationManager) {
        let status = manager.authorizationStatus
        Task { @MainActor in self.authorizationChanged(to: status) }
    }

    nonisolated func locationManager(_ manager: CLLocationManager, didUpdateLocations locations: [CLLocation]) {
        guard let loc = locations.last else {
            Task { @MainActor in self.fixFailed(transient: true) }
            return
        }
        let lat = loc.coordinate.latitude
        let lon = loc.coordinate.longitude
        Task { @MainActor in self.deliverFix(lat: lat, lon: lon) }
    }

    nonisolated func locationManager(_ manager: CLLocationManager, didFailWithError error: Error) {
        // `.locationUnknown` is "the fix isn't ready", every other code is final.
        let transient = (error as? CLError)?.code == .locationUnknown
        let code = (error as? CLError)?.code.rawValue ?? -1
        Task { @MainActor in
            self.log.notice("gate: CoreLocation failed, code=\(code, privacy: .public) transient=\(transient, privacy: .public)")
            self.fixFailed(transient: transient)
        }
    }
}
#if DEBUG
extension LocationCityResolver.Outcome {
    /// The answer a UI test forces through the launch's hook variables, nil when it forces none — the seam
    /// the picker's "use my location" button shares with the first-launch gate (`KINOWO_FORCE_DETECTED_CITY`),
    /// so a test drives it with no CoreLocation dialog and no fix timeout. `KINOWO_FORCE_LOCATE_UNAVAILABLE`
    /// covers the miss case and is read FIRST, so a test can reach the picker through the first-launch hit
    /// and still drive the button's own miss.
    static func forced(by hooks: [String: String], among cities: [City]) -> LocationCityResolver.Outcome? {
        if hooks["KINOWO_FORCE_LOCATE_UNAVAILABLE"] == "1" { return .unavailable }
        return hooks["KINOWO_FORCE_DETECTED_CITY"]
            .flatMap { slug in cities.first { $0.slug == slug } }
            .map { .city($0) }
    }
}
#endif

/// Resumes a continuation with whichever answer arrives first — the held-fix
/// read or its deadline — and drops the other.
private final class FirstAnswer: Sendable {
    private let continuation: OSAllocatedUnfairLock<CheckedContinuation<CLLocation?, Never>?>
    init(_ continuation: CheckedContinuation<CLLocation?, Never>) {
        self.continuation = OSAllocatedUnfairLock(initialState: continuation)
    }

    func resume(_ answer: CLLocation?) {
        let pending = continuation.withLock { pending in
            defer { pending = nil }
            return pending
        }
        pending?.resume(returning: answer)
    }
}
#endif
