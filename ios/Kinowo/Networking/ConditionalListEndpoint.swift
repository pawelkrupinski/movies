import Foundation
// See `RepertoireClient.swift`: a no-op in the Xcode app's flat module, true
// only in the `KinowoNetworking` SPM target that lets `swift test` drive this.
#if canImport(KinowoCore)
@testable import KinowoCore
#endif
#if canImport(KinowoAuth)
@testable import KinowoAuth
#endif

/// Which listing a store reads: the deployment's bare host and the city on it.
struct ListingAddress {
    var base: URL = kinowoBaseURL
    var citySlug: String = City.default.slug
}

/// The `/{city}/api/{endpoint}` list fetch `RepertoireStore` and
/// `DetailsStore` share: which deployment + city it points at, the
/// Last-Modified conditional GET against a `ConditionalPayloadCache`, the
/// freshness stamp behind `reloadIfStale`, and dropping a response that
/// lands after a switch re-pointed it. The stores keep only their own
/// published state and what they do with a payload.
@MainActor
final class ConditionalListEndpoint<Payload: Codable & Sendable> {
    private(set) var base: URL
    private(set) var citySlug: String
    private(set) var url: URL
    private let endpoint: String
    private let cache: ConditionalPayloadCache<Payload>
    private let session: URLSession
    private var lastReloadedAt: Date?

    private let staleAfter: TimeInterval = 60

    init(base: URL, citySlug: String, endpoint: String,
         cache: ConditionalPayloadCache<Payload>, session: URLSession) {
        self.base = base
        self.citySlug = citySlug
        self.endpoint = endpoint
        self.cache = cache
        self.session = session
        self.url = City.apiURL(base: base, slug: citySlug, endpoint: endpoint)
    }

    /// Re-point at `base` + `citySlug` (either may be unchanged). Returns
    /// false — and changes nothing — when that is the URL already in use;
    /// otherwise forgets the freshness stamp so the next reload fetches.
    func repoint(base: URL? = nil, citySlug: String? = nil) -> Bool {
        let nextBase = base ?? self.base
        let nextCity = citySlug ?? self.citySlug
        let next = City.apiURL(base: nextBase, slug: nextCity, endpoint: endpoint)
        guard next != url else { return false }
        self.base = nextBase
        self.citySlug = nextCity
        url = next
        lastReloadedAt = nil
        return true
    }

    /// Whether the last successful load is older than a minute (or never happened).
    func isStale(now: Date) -> Bool {
        guard let last = lastReloadedAt else { return true }
        return now.timeIntervalSince(last) >= staleAfter
    }

    /// Stamp a load that bypassed `fetch` (the UI-test fixture path).
    func markReloaded(now: Date) { lastReloadedAt = now }

    /// The disk-cached body for the current deployment + city, if any.
    func cachedBody() -> [Payload]? { cache.load(deployment: base, city: citySlug) }

    /// What a 304 hands a caller holding nothing. It vouches for the CACHED entry, which is the caller's copy
    /// only if the caller read it in. It may not have (a launch reads the disk before a deep link re-points the
    /// store), and taking the 304 at face value would then leave an empty listing on a city that has a full one.
    private func held(when callerIsEmpty: () -> Bool, deployment: URL, city: String) -> [Payload]? {
        callerIsEmpty() ? cache.load(deployment: deployment, city: city) : nil
    }

    /// Conditional GET of the current URL. `callerIsEmpty` is asked once the
    /// response lands, so a 304 hands back the cached body exactly when the
    /// caller is holding nothing. A failure after the endpoint was re-pointed
    /// is reported as `.superseded`, not thrown: it belongs to the old city.
    func fetch(now: Date, callerIsEmpty: () -> Bool) async throws -> ConditionalFetchOutcome<Payload> {
        let requestURL = url
        let city = citySlug
        let deployment = base
        let lastModified = await cache.lastModified(deployment: deployment, city: city)
        let attempt = await Attempt.send(ConditionalGet.request(url: requestURL, lastModified: lastModified), over: session)
        switch ConditionalGet.reply(attempt, sentURL: requestURL, currentURL: url) as ConditionalGet.Reply<Payload> {
        case .superseded:
            return .superseded
        case .notModified:
            lastReloadedAt = now
            return .notModified(cached: held(when: callerIsEmpty, deployment: deployment, city: city))
        case .fresh(let decoded, body: let body, lastModified: let stamp):
            lastReloadedAt = now
            cache.saveInBackground(body: body, deployment: deployment, city: city, lastModified: stamp)
            return .fresh(decoded)
        case .failed(let error):
            throw error
        }
    }
}
