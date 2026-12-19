import Foundation
import Observation

/// The live country + city catalog the app runs off. It is:
///  - **seeded** from the bundled `catalog-seed.json` (shipped in the distro), so
///    a fresh install renders offline and its very first fetch already carries the
///    build's ETag — a `304` when the app is current with the server;
///  - **refreshed** on each app open with a conditional GET (`If-None-Match`), so
///    a country/city added server-side appears without an app update; and
///  - **persisted**, so a relaunch starts from the last fetch, not the seed.
///
/// It publishes `countries`/`cities` for the UI; the per-country query logic lives
/// on `[City]`/`[Country]` (KinowoCore, unit-tested) and is called through here.
@MainActor
@Observable
final class CatalogStore {
    /// What the app runs off now: seeded, persisted or fetched (see `CatalogSnapshot`).
    private(set) var snapshot: CatalogSnapshot
    var countries: [Country] { snapshot.countries }
    var cities: [City] { snapshot.cities }
    /// The server's old-owner table: which country a link naming none means.
    var bareSlugOwners: [String: String] { snapshot.bareSlugOwners }
    /// The server's genre table: what a link's `?genre=` spelling means.
    var genreSpellings: GenreSpellings { snapshot.genreSpellings }

    private let session: URLSession
    private let cache: CatalogCache
    private var lastFetched: Date?
    /// Revalidate at most hourly on foreground; a cold open always revalidates.
    private let staleAfter: TimeInterval = 60 * 60

    init(session: URLSession = .shared, cache: CatalogCache = CatalogCache(), launch: LaunchEnvironment) {
        self.session = session
        self.cache = cache
        cache.clearForUITests(launch)
        snapshot = CatalogSnapshot.launch(persisted: cache.load(), seed: cache.loadSeed(from: launch.resources))
    }

    /// Cold-open refresh: always revalidates against `baseURL`.
    func reload(baseURL: URL, now: Date) async { await fetch(baseURL: baseURL, now: now) }

    /// Foreground refresh: revalidates only if the last fetch is older than
    /// [staleAfter], so returning to the app repeatedly doesn't spam the server.
    func reloadIfStale(baseURL: URL, now: Date) async {
        if let last = lastFetched, now.timeIntervalSince(last) < staleAfter { return }
        await fetch(baseURL: baseURL, now: now)
    }

    private func fetch(baseURL: URL, now: Date) async {
        let attempt = await Attempt.send(CatalogSnapshot.request(baseURL: baseURL, etag: snapshot.etag), over: session)
        switch CatalogSnapshot.reply(attempt) {
        case .unchanged:
            lastFetched = now
        case .fresh(let fetched, body: let body):
            snapshot = fetched
            lastFetched = now
            cache.save(body: body, etag: fetched.etag)
        case .ignored:
            break
        }
    }

    // MARK: - Per-country query passthroughs (delegating to the pure helpers)

    /// The link `url` names, resolved against the live catalog; nil when it is none of ours.
    func deepLink(from url: URL) -> DeepLink? {
        DeepLink.parse(url, cities: cities, bareSlugOwners: bareSlugOwners, genreSpellings: genreSpellings,
                       languageTokensOfCountry: { versionTokens(ofCountry: $0).accepted })
    }

    func matching(_ query: String, inCountry code: String) -> [City] { cities.matching(query, inCountry: code) }
    func regions(inCountry code: String) -> [String] { cities.regions(inCountry: code) }
    func topLevelRows(matching query: String, inCountry code: String) -> [City.PickerRow] {
        cities.topLevelRows(matching: query, inCountry: code)
    }
    func matching(_ query: String, inCountry code: String, region: String?) -> [City] {
        cities.matching(query, inCountry: code, region: region)
    }
    func secondLevelRows(matching query: String, inCountry code: String, region: String) -> [City.PickerRow] {
        cities.secondLevelRows(matching: query, inCountry: code, region: region)
    }
    func searchRows(matching query: String, inCountry code: String) -> [City.SearchRow] {
        cities.searchRows(matching: query, inCountry: code)
    }
    func matching(_ query: String, inCountry code: String, region: String, subregion: String) -> [City] {
        cities.matching(query, inCountry: code, region: region, subregion: subregion)
    }
    func defaultCity(inCountry code: String) -> City? { cities.defaultCity(inCountry: code) }
    /// The zone to reason about `slug`'s showtimes in — its own where the catalog
    /// gave it one, else the country's. The one place the app resolves a city to a
    /// clock, so the pruning and the day buckets cannot disagree.
    func zone(ofSlug slug: String?, inCountry country: Country) -> TimeZone {
        cities.zone(ofSlug: slug, inCountry: country.code, fallback: country.timeZone)
    }
    func nearestWithin100km(lat: Double, lon: Double, inCountry code: String) -> City? {
        cities.nearestWithin100km(lat: lat, lon: lon, inCountry: code)
    }
    func switchSuggestion(chosenSlug: String, lat: Double, lon: Double, lastPromptKey: String?, inCountry code: String) -> City.CitySwitchSuggestion? {
        cities.switchSuggestion(chosenSlug: chosenSlug, lat: lat, lon: lon, lastPromptKey: lastPromptKey, inCountry: code)
    }

    /// The country for a (possibly legacy) persisted code, from the live list,
    /// falling back to the compile-time registry.
    func country(code: String?) -> Country {
        countries.withCode(Country.normalizeCode(code)) ?? Country.byCode(code)
    }
    /// The version-filter pair of `countryCode` — what a deep link's `?lang=` is
    /// validated against, the pair being the linked city's country's own.
    func versionTokens(ofCountry countryCode: String) -> VersionTokens {
        country(code: countryCode).versionTokens
    }
    var isSwitchable: Bool { countries.isSwitchable }
    func currentSlugByFormer(inCountry country: Country) -> [String: String] {
        cities.currentSlugByFormer(inCountry: country.code)
    }
}
